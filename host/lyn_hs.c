#define _DARWIN_C_SOURCE
#define _DEFAULT_SOURCE
#define _POSIX_C_SOURCE 200809L
#include "lyn_hs.h"
#include "lyn_core.h"
#include "lyn_crypto.h"
#include "lyn_draw.h"
#include "lyn_http.h"
#include "lyn_runtime.h"

#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

const LynHsApp *lyn_hs_app; /* set by the main() of a compiled app; NULL in the program that has none */

/* ================= One lock, but not while Haskell works =================
 * The host's data (the database's connection, sessions, live events) has one lock. A request holds it, gives it back
 * while the app's own code runs, and takes it again for each thing the app asks of the host. So several requests run at
 * the same time, and one that computes for long stops nobody. From BEGIN to COMMIT the lock stays: the transaction is
 * on the connection that all share. */
static _Thread_local bool t_in, t_tx;
static _Thread_local int t_depth; /* transactions in the open one */

static LynVal *A(const LynVal *a, size_t i) { return lyn_arr_get(a, i); }
static const char *S(const LynVal *a, size_t i) { return lyn_as_str(lyn_arr_get(a, i), ""); }

/* ================= What the app asks for ================= */

/* An app never gets the bytes of an upload: it names the file, and the server writes it into the storage */
static LynVal *without_bytes(const LynVal *files) {
    LynVal *l = lyn_p(files ? lyn_clone(files) : lyn_arr());
    for (size_t i = 0; i < lyn_arr_len(l); i++) {
        LynVal *f = lyn_arr_get(l, i);
        lyn_obj_del(f, "data");
        lyn_obj_set_str(f, "name", lyn_obj_get_str(f, "filename", ""));
        lyn_obj_set_str(f, "type", lyn_obj_get_str(f, "mime", ""));
    }
    return l;
}

static LynVal *req_map(void) {
    LynReqCtx *rc = lyn_cur_rc();
    LynVal *o = lyn_p(lyn_obj());
    static const char *const K[] = {"method", "path", "query", "params", "headers", "cookies", "body", "raw_body", "files", "ip", NULL};
    for (int i = 0; K[i]; i++) { const LynVal *v = rc && rc->req ? lyn_obj_get(rc->req, K[i]) : NULL; lyn_obj_set(o, K[i], v ? lyn_clone(strcmp(K[i], "files") == 0 ? without_bytes(v) : v) : lyn_null()); }
    return o;
}

static LynVal *known_only(const LynVal *user) { /* a password hash is no part of who somebody is */
    if (!user) return NULL;
    LynVal *u = lyn_p(lyn_clone(user));
    lyn_db_drop_secrets(u);
    return u;
}

static bool keep_upload(LynApp *app, const LynVal *req, const LynVal *file, const char *name) {
    const LynVal *files = lyn_obj_get(req, "files");
    for (size_t i = 0; i < lyn_arr_len(files); i++) {
        const LynVal *f = lyn_arr_get(files, i), *d = lyn_obj_get(f, "data");
        if (strcmp(lyn_obj_get_str(f, "field", ""), lyn_obj_get_str(file, "field", "?")) != 0 || strcmp(lyn_obj_get_str(f, "filename", ""), lyn_obj_get_str(file, "filename", "?")) != 0) continue;
        (void)app;
        return d && d->type == LYN_STR && lyn_obj_get_bool(f, "safe", false) && storage_put(name, d->u.s.ptr, d->u.s.len);
    }
    return false;
}
static bool is_utf8(const char *s, size_t n) {
    for (size_t i = 0; i < n;) {
        unsigned char c = (unsigned char)s[i];
        size_t k = c < 0x80 ? 1 : c >= 0xC2 && c < 0xE0 ? 2 : c >= 0xE0 && c < 0xF0 ? 3 : c >= 0xF0 && c < 0xF5 ? 4 : 0;
        if (!k || i + k > n) return false;
        for (size_t j = 1; j < k; j++) if (((unsigned char)s[i + j] & 0xC0) != 0x80) return false;
        unsigned char d = k > 1 ? (unsigned char)s[i + 1] : 0;
        if ((c == 0xE0 && d < 0xA0) || (c == 0xED && d > 0x9F) || (c == 0xF0 && d < 0x90) || (c == 0xF4 && d > 0x8F)) return false;
        i += k;
    }
    return true;
}

/* Only the app says what is markup. A value from outside (a request, the database, a cache) that has the field for
 * it is an ordinary map: the field goes. */
static LynVal *no_markup(LynVal *v) {
    if (!v) return v;
    if (v->type == LYN_ARR) for (size_t i = 0; i < v->u.a.len; i++) no_markup(v->u.a.items[i]);
    if (v->type == LYN_OBJ) {
        lyn_obj_del(v, "\1html");
        for (size_t i = 0; i < v->u.o.len; i++) no_markup(v->u.o.entries[i].val);
    }
    return v;
}

/* gives a value of the request (or NULL for null); *end: the call of the app is over */
/* A component with parts that change: its browser code comes with the page; gives its id there */
static LynVal *island(LynReqCtx *rc, const char *name) {
    const LynVal *info = lyn_obj_get(rc->app->comp_js, name);
    if (!info) return NULL;
    rc->needs_lyn = true;
    if (lyn_obj_get_bool(info, "needs_blocks", false))  rc->needs_blocks = true;
    if (lyn_obj_get_bool(info, "needs_components", false)) rc->needs_components = true;
    if (lyn_obj_get_bool(info, "needs_context", false)) rc->needs_context = true;
    if (lyn_obj_get_bool(info, "needs_server", false))  rc->needs_server = true;
    if (lyn_obj_get_bool(info, "needs_live", false))    rc->needs_live = true;
    if (!lyn_obj_has(rc->used_comps, name)) lyn_obj_set_str(rc->used_comps, name, lyn_obj_get_str(info, "js", ""));
    if (!*rc->island_pre) {
        static _Atomic unsigned pages;
        snprintf(rc->island_pre, sizeof(rc->island_pre), "c%x-", ++pages);
    }
    return lyn_p(lyn_str(lyn_fmt("%s%d", rc->island_pre, ++rc->island_seq)));
}

static LynVal *answer(const char *op, const LynVal *a, bool *end) {
#define IS(x) (strcmp(op, x) == 0)
#define YES(b) lyn_p(lyn_bool(b))
#define TXT(s) lyn_p(lyn_str(s))
#define NUM(n) lyn_p(lyn_int(n))
    LynReqCtx *rc = lyn_cur_rc();
    LynApp *app = rc ? rc->app : NULL;
    if (!rc || !app) return NULL;
    if (!strncmp(op, "db.", 3)) {
        LynDb *db = app->db;
        if (!db) { lyn_throw(500, "This app has no database: set \"database\" in lyn.json"); return NULL; }
        const char *sql = S(a, 0);
        const LynVal *params = A(a, 1);
        LynVal *r = NULL;
        db->last_err[0] = '\0';
        if (IS("db.query")) r = lyn_p(lyn_db_query(db, sql, params));
        else if (IS("db.one")) r = lyn_p(lyn_db_query_one(db, sql, params));
        else if (IS("db.exec")) r = NUM(lyn_db_exec(db, sql, params));
        else if (IS("db.insert")) { int64_t n = lyn_db_exec(db, sql, params); r = NUM(n < 0 ? 0 : lyn_db_last_insert_id(db)); }
        else if (IS("db.begin")) { /* one in another one is a part of it, that can fail alone */
            if (t_tx) { lyn_db_exec(db, "SAVEPOINT lyn_part", NULL); t_depth++; }
            else { t_depth = 0; lyn_db_begin(db); }
        }
        else if (IS("db.commit")) { if (t_tx && t_depth > 0) { t_depth--; lyn_db_exec(db, "RELEASE lyn_part", NULL); } else lyn_db_commit(db); }
        else if (IS("db.rollback")) {
            if (t_tx && t_depth > 0) { t_depth--; lyn_db_exec(db, "ROLLBACK TO lyn_part", NULL); lyn_db_exec(db, "RELEASE lyn_part", NULL); } else lyn_db_rollback(db);
        }
        else if (IS("db.try")) { /* the app looks at the error itself */
            int64_t n = lyn_db_exec(db, sql, params);
            r = lyn_p(lyn_obj());
            if (n < 0 || db->last_err[0]) lyn_obj_set_str(r, "error", db->last_err[0] ? db->last_err : "The database refused this"); else lyn_obj_set_int(r, "n", n);
            db->last_err[0] = '\0';
        }
        if (db->last_err[0]) {
            char msg[400];
            snprintf(msg, sizeof(msg), "%s, in: %.150s", db->last_err, sql);
            lyn_throw(500, msg);
            return NULL;
        }
        return r;
    }
    if (IS("context")) { /* the value that this page has for the name; the first component that asks says what it is */
        LynVal *v = lyn_ctx_get(&rc->ctx, S(a, 0));
        if (!v) {
            v = lyn_clone(A(a, 1));
            lyn_db_drop_secrets(v);
            lyn_ctx_set(&rc->ctx, S(a, 0), v, LYN_CTX_SAFE);
        }
        return v;
    }
    if (IS("live")) {
        LynVal *m = lyn_p(lyn_obj());
        lyn_obj_set_str(m, "channel", S(a, 0));
        lyn_obj_set_int(m, "cursor", rc->live_from); /* from before the values were read: nothing in between is missed */
        if (*S(a, 1)) { /* the name in the app becomes the name for the browser */
            const char *wire = NULL;
            for (size_t i = 0; app->rpc && i < app->rpc->u.o.len; i++) if (strcmp(lyn_as_str(app->rpc->u.o.entries[i].val, ""), S(a, 1)) == 0) wire = app->rpc->u.o.entries[i].key;
            lyn_obj_set_str(m, "rpc", wire ? wire : S(a, 1));
            lyn_obj_set(m, "args", lyn_arr());
        }
        return m;
    }
    if (IS("island")) return island(rc, S(a, 0));
    if (IS("guard")) { /* <AdminPanel /> in a page: is this visitor allowed to see it? */
        const LynVal *meta = lyn_obj_get(app->components, S(a, 0));
        char why[256] = "";
        return YES(!meta || lyn_guard(rc, lyn_obj_get(meta, "annotations"), S(a, 0), why, sizeof(why)) == 0);
    }
    if (IS("auth.user")) return known_only(rc->user);
    if (IS("auth.login")) { if (!lyn_req_login(rc, A(a, 0))) lyn_throw(500, "login needs a record with the field id"); return NULL; }
    if (IS("auth.logout")) { lyn_req_logout(rc); return NULL; }
    if (IS("auth.end_sessions")) { auth_end_sessions(S(a, 0)); return NULL; }
    if (IS("auth.is_allowed")) return YES(lyn_req_can(rc, S(a, 0)));
    if (IS("auth.require_perm")) { if (!lyn_req_can(rc, S(a, 0))) lyn_throw(rc->user ? 403 : 401, rc->user ? "You may not do this" : "Sign in first"); return NULL; }
    if (IS("auth.grant")) {
        const LynVal *l = A(a, 1);
        if (!app->perms->code) { lyn_throw(500, "grant belongs into a function with -- @Init: it says what the roles of the app may do"); return NULL; }
        for (size_t i = 0; i < lyn_arr_len(l); i++) lyn_perms_grant_by_code(app->perms, S(a, 0), S(l, i));
        return NULL;
    }
    if (IS("auth.hash")) return TXT(auth_hash(S(a, 0)));
    if (IS("auth.verify")) return YES(auth_verify(S(a, 0), lyn_as_str(A(a, 1), "")));
    if (IS("auth.is_dev")) return YES(is_dev());
    if (IS("session.get")) return session_get(S(a, 0));
    if (IS("session.set")) { session_set(S(a, 0), A(a, 1)); return NULL; }
    if (IS("session.del")) { session_del(S(a, 0)); return NULL; }
    if (IS("jwt.sign")) { char *t = lyn_token_sign(lyn_env_app_key(&app->env), "app", "app", A(a, 0), (int)lyn_as_int(A(a, 1), 3600)); LynVal *v = TXT(t); free(t); return v; }
    if (IS("jwt.verify")) { char why[200]; return lyn_p(lyn_token_verify(lyn_env_app_key(&app->env), S(a, 0), "app", "app", why, sizeof(why))); }
    if (IS("http.req")) return req_map();
    if (IS("http.param")) return TXT(req_param(S(a, 0)));
    if (IS("http.query")) return TXT(req_query(S(a, 0)));
    if (IS("http.header")) return TXT(req_header(S(a, 0)));
    if (IS("http.body")) return req_body();
    if (IS("http.files")) return without_bytes(rc->req ? lyn_obj_get(rc->req, "files") : NULL);
    if (IS("http.cookie")) { /* as encodeURIComponent wrote it in the browser */
        const char *v = rc->req ? lyn_obj_get_str(lyn_obj_get(rc->req, "cookies"), S(a, 0), "") : "";
        char *t = lyn_path_decode(v, strlen(v));
        LynVal *o = is_utf8(t, strlen(t)) ? TXT(t) : TXT("");
        free(t);
        return o;
    }
    if (IS("http.set_header")) { if (!lyn_page_set_header(&rc->page, S(a, 0), S(a, 1))) lyn_throw(500, "This header can't be set"); return NULL; }
    if (IS("http.status")) { int64_t n = lyn_as_int(A(a, 0), 200); if (n < 200 || n > 599) lyn_throw(500, "A status is a number from 200 to 599"); else rc->page.status = (int)n; return NULL; }
    if (IS("http.redirect") || IS("http.redirect_away")) {
        if (!lyn_page_redirect(&rc->page, S(a, 0), 302, IS("http.redirect_away"))) lyn_throw(500, IS("http.redirect") ? "redirect goes to pages of this site only (\"/...\")" : "This isn't an address to go to");
        *end = true;
        return NULL;
    }
    if (IS("http.respond")) {
        const LynVal *t = A(a, 2);
        int64_t n = lyn_as_int(A(a, 0), 200);
        const char *kind = S(a, 1);
        bool ok = n >= 200 && n <= 599 && strchr(kind, '/');
        for (const char *p = kind; *p; p++) if ((unsigned char)*p < 32) ok = false;
        if (!ok) { lyn_throw(500, "respond takes a status, a type like \"text/csv\" and a text"); return NULL; }
        Page_raw((int)n, kind, t && t->type == LYN_STR ? t->u.s.ptr : "", t && t->type == LYN_STR ? t->u.s.len : 0);
        *end = true;
        return NULL;
    }
    if (IS("http.csv")) { Page_csv(S(a, 0), A(a, 1)); *end = true; return NULL; }
    if (IS("page.title")) { Page_title(S(a, 0)); return NULL; }
    if (IS("page.stylesheet")) { Page_stylesheet(S(a, 0)); return NULL; }
    if (IS("page.meta")) {
        LynBuf b; lynbuf_init(&b);
        lynbuf_puts(&b, "<meta name=\"");
        lyn_html_escape_into(S(a, 0), strlen(S(a, 0)), &b);
        lynbuf_puts(&b, "\" content=\"");
        lyn_html_escape_into(S(a, 1), strlen(S(a, 1)), &b);
        lynbuf_puts(&b, "\" />");
        Page_head(b.data);
        lynbuf_free(&b);
        return NULL;
    }
    if (IS("throw")) {
        int64_t n = lyn_as_int(A(a, 0), 500);
        lyn_throw(n >= 400 && n <= 599 ? (int)n : 500, S(a, 1));
        return NULL;
    }
    if (IS("invalid")) { lyn_throw_invalid(A(a, 0)); return NULL; }
    if (IS("admin.group")) { admin_group(S(a, 0), S(a, 1), (int)lyn_as_int(A(a, 2), 100), S(a, 3)); return NULL; }
    if (IS("log")) { char *t = lyn_json_stringify(a); fprintf(stderr, "[app] %s\n", t); free(t); return NULL; } /* as JSON: a line stays a line */
    if (IS("live.allow")) { live_allow(S(a, 0), S(a, 1)); return NULL; }
    if (IS("live.publish")) { LynVal *v = lyn_p(lyn_clone(A(a, 1))); lyn_db_drop_secrets(v); live_emit(S(a, 0), v); return NULL; }
    if (IS("cache.get")) return cache_get(S(a, 0));
    if (IS("cache.set")) { int64_t n = lyn_as_int(A(a, 2), 60); cache_set(S(a, 0), A(a, 1), n < 0 ? 0 : n > 31536000 ? 31536000 : (int)n); return NULL; }
    if (IS("cache.del")) { cache_del(S(a, 0)); return NULL; }
    if (IS("queue.push")) {
        if (!lyn_obj_has(app->jobs, S(a, 0))) { lyn_throw(500, "There is no function with this -- @Job"); return NULL; }
        size_t n = lyn_arr_len(a); /* the job, its value, a key, an owner, in how many seconds */
        return NUM(lyn_queue_push(&app->queue, S(a, 0), A(a, 1), 0, n > 4 ? (int)lyn_as_int(A(a, 4), 0) : 0, n > 2 ? S(a, 2) : NULL, n > 3 ? S(a, 3) : NULL, 3));
    }
    if (IS("queue.get")) return queue_get(lyn_as_int(A(a, 0), 0));
    if (IS("queue.progress")) {
        if (rc->job_id) queue_progress(rc->job_id, rc->job_lease, (int)lyn_as_int(A(a, 0), 0), S(a, 1));
        return NULL;
    }
    if (IS("mail.send")) return YES(mail_send(S(a, 0), S(a, 1), S(a, 2)));
    if (strncmp(op, "storage.", 8) == 0) { const LynVal *p = A(a, 0); if (!p || p->type != LYN_STR || memchr(p->u.s.ptr, 0, p->u.s.len)) return IS("storage.get") ? NULL : IS("storage.url") ? TXT("") : YES(false); }
    if (IS("storage.put")) { const LynVal *t = A(a, 1); return YES(t && t->type == LYN_STR && storage_put(S(a, 0), t->u.s.ptr, t->u.s.len)); }
    if (IS("storage.put_upload")) return YES(keep_upload(app, rc->req, A(a, 1), S(a, 0)));
    if (IS("storage.get")) { size_t n = 0; char *t = storage_get(S(a, 0), &n); return t && is_utf8(t, n) ? lyn_p(lyn_strn(t, n)) : NULL; }
    if (IS("storage.del")) return YES(storage_del(S(a, 0)));
    if (IS("storage.url")) return TXT(storage_url(S(a, 0), (int)lyn_as_int(A(a, 1), 300)));
    if (IS("crypto.sha256")) { const LynVal *t = A(a, 0); char h[65]; lyn_sha256_hex((const uint8_t *)S(a, 0), t && t->type == LYN_STR ? t->u.s.len : 0, h); return TXT(h); }
    if (IS("crypto.hmac")) { char h[65]; const LynVal *t = A(a, 1); lyn_hmac_sha256_hex((const uint8_t *)S(a, 0), strlen(S(a, 0)), (const uint8_t *)S(a, 1), t && t->type == LYN_STR ? t->u.s.len : 0, h); return TXT(h); }
    if (IS("crypto.random")) { int64_t n = lyn_as_int(A(a, 0), 16); char *t = lyn_random_hex(n < 1 ? 1 : n > 1024 ? 1024 : (size_t)n); LynVal *v = TXT(t); free(t); return v; }
    if (IS("crypto.same")) return YES(lyn_ct_equal(S(a, 0), strlen(S(a, 0)), S(a, 1), strlen(S(a, 1))));
    if (IS("env.get")) return TXT(lyn_env_get(&app->env, S(a, 0), S(a, 1)));
    if (IS("time.now")) return NUM((int64_t)time(NULL));
    if (IS("time.today")) return TXT(date_today());
    if (IS("time.add_days")) { int64_t n = lyn_as_int(A(a, 1), 0); return TXT(n > 4000000 || n < -4000000 ? "" : date_add(S(a, 0), (int)n)); }
    lyn_throw(500, lyn_fmt("the server knows no \"%s\"", op));
    return NULL;
#undef IS
}


/* flag: 0 a value, 1 the call of the app is over (a redirect), 2 an error; the text is malloc's */
char *lyn_hs_host(const char *op, const char *json, size_t n, int *flag, size_t *len) {
    if (!t_tx) lyn_rt_lock();
    LynReqCtx *rc = lyn_cur_rc();
    char *text = lyn_pstr(lyn_strndup(json, n));
    LynVal *a = lyn_p(lyn_json_parse_ex(text, n, LYN_HS_MOST, LYN_JSON_MAX_DEPTH, NULL, 0)); /* the app's own values: a file may be in them */
    bool end = false;
    if (rc) rc->err_status = 0;
    const LynVal *v = answer(op, a, &end);
    char *out;
    *flag = end ? 1 : rc && rc->err_status ? 2 : 0;
    if (*flag == 2) {
        LynVal *e = lyn_p(lyn_obj());
        lyn_obj_set_int(e, "status", rc->err_status);
        lyn_obj_set_str(e, "message", rc->err_msg);
        out = lyn_json_stringify(e);
    }
    else out = v ? lyn_json_stringify((v->type != LYN_OBJ && v->type != LYN_ARR) ? v : no_markup(lyn_p(lyn_clone(v)))) : lyn_strdup("null");
    *len = strlen(out);
    if (rc && rc->app && rc->app->db) t_tx = lyn_db_in_transaction(rc->app->db);
    if (!t_tx) lyn_rt_unlock();
    return out;
}

/* ================= Loading and calling ================= */

bool lyn_hs_open(char *err, size_t cap) {
    static bool started;
    if (!lyn_hs_app) { snprintf(err, cap, "this program has no app in it"); return false; }
    if (!started) { started = true; lyn_hs_app->start(); }
    return true;
}

/* When calls began, so that serve sees one that never ends although its time is over */
enum { CALLS = 512 };
static struct { _Atomic long began; pthread_t who; } g_calls[CALLS];
static int oldest(long *t) {
    int at = -1;
    *t = 0;
    for (int i = 0; i < CALLS; i++) { long b = atomic_load(&g_calls[i].began); if (b > 0 && (at < 0 || b < *t)) { at = i; *t = b; } }
    return at;
}
long lyn_hs_busy(void) { long t; return oldest(&t) < 0 ? 0 : (long)time(NULL) - t; }
pthread_t lyn_hs_who(void) { long t; int i = oldest(&t); return i < 0 ? pthread_self() : g_calls[i].who; }

/* The answer belongs to the caller; NULL when the call ended without one */
static char *call(LynReqCtx *rc, const char *kind, const char *name, const char *args) {
    if (!rc) return NULL;
    if (!rc->app || !lyn_hs_app || t_in) { rc->err_status = 500; snprintf(rc->err_msg, sizeof(rc->err_msg), "The app isn't there"); return NULL; }
    LynReqCtx *prev = lyn_cur_rc();
    lyn_set_cur_rc(rc);
    int slot = -1, status = 0;
    long none;
    for (int i = 0; i < CALLS && slot < 0; i++) { none = 0; if (atomic_compare_exchange_strong(&g_calls[i].began, &none, -1)) slot = i; }
    if (slot >= 0) { g_calls[slot].who = pthread_self(); atomic_store(&g_calls[slot].began, (long)time(NULL)); }
    t_in = true;
    lyn_rt_unlock();
    int most = atoi(lyn_env_get(&rc->app->env, "LYN_MAX_SECONDS", "60"));
    char *out = lyn_hs_app->call(kind, name, args, strlen(args), most < 1 || most > 86400 ? 60 : most, &status);
    if (!t_tx) lyn_rt_lock(); /* (an open transaction kept it; the end of the request takes it back) */
    t_tx = false;
    t_in = false;
    if (slot >= 0) atomic_store(&g_calls[slot].began, 0);
    if (status == 1) { free(out); out = NULL; rc->err_status = 0; }
    else if (status >= 400) {
        LynVal *e = lyn_json_parse(out ? out : "{}", NULL, 0);
        const LynVal *fields = lyn_obj_get(e, "fields");
        if (fields && fields->type == LYN_OBJ) lyn_throw_invalid(fields);
        else {
            rc->err_status = status;
            snprintf(rc->err_msg, sizeof(rc->err_msg), "%s", lyn_obj_get_str(e, "message", "Something went wrong"));
        }
        const char *at = lyn_obj_get_str(e, "file", "");
        if (*at) {
            snprintf(rc->err_at, sizeof(rc->err_at), "%s", at);
            rc->err_file = rc->err_at;
            rc->err_line = (int)lyn_obj_get_int(e, "line", 1);
        }
        lyn_free(e);
        free(out);
        out = NULL;
    } else rc->err_status = 0;
    lyn_set_cur_rc(prev);
    return out;
}

char *lyn_hs_comp(LynReqCtx *rc, const char *name, const LynVal *props, const char *children) {
    LynVal *p = props && props->type == LYN_OBJ ? no_markup(lyn_clone(props)) : lyn_obj();
    if (children && *children) { LynVal *c = lyn_obj(); lyn_obj_set_str(c, "\1html", children); lyn_obj_set(p, "children", c); }
    char *args = lyn_json_stringify(p), *t = call(rc, "comp", name, args);
    lyn_free(p);
    free(args);
    return t;
}

static LynVal *value_of(char *t) {
    if (!t) return NULL;
    LynVal *v = lyn_json_parse_ex(t, strlen(t), LYN_HS_MOST, LYN_JSON_MAX_DEPTH, NULL, 0);
    free(t);
    return v;
}

LynVal *lyn_hs_fn(LynReqCtx *rc, const char *name, const LynVal *args) {
    LynVal *clean = no_markup(args ? lyn_clone(args) : lyn_arr());
    char *a = lyn_json_stringify(clean);
    lyn_free(clean);
    char *t = call(rc, "fn", name, a);
    free(a);
    return value_of(t);
}
LynVal *lyn_hs_endpoint(LynReqCtx *rc, const char *name) { /* the parts of the address are its parameters */
    const LynVal *in_path = rc && rc->req ? lyn_obj_get(rc->req, "params") : NULL;
    char *a = in_path && in_path->type == LYN_OBJ ? lyn_json_stringify(in_path) : lyn_strdup("{}");
    LynVal *v = value_of(call(rc, "endpoint", name, a));
    free(a);
    return v;
}
LynVal *lyn_hs_job(LynReqCtx *rc, const char *name, const LynVal *payload, int64_t id, const char *lease) {
    LynVal *clean = no_markup(payload ? lyn_clone(payload) : lyn_null());
    char *a = lyn_json_stringify(clean);
    lyn_free(clean);
    rc->job_id = id;
    rc->job_lease = lease;
    char *t = call(rc, "job", name, a);
    free(a);
    return value_of(t);
}
void lyn_hs_init(LynReqCtx *rc, const char *name) { lyn_rt_lock(); free(call(rc, "init", name, "[]")); lyn_rt_unlock(); }
