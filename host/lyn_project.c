#define _DARWIN_C_SOURCE
#define _DEFAULT_SOURCE
#define _POSIX_C_SOURCE 200809L
#include "lyn_project.h"
#include "lyn_activity.h"
#include "lyn_core.h"
#include "lyn_lang.h"
#include "lyn_compiler.h"
#include "lyn_crypto.h"
#include "lyn_hs.h"
#include "lyn_runtime.h"
#include "lyn_runtime_files.h"

#include <ctype.h>
#include <dirent.h>
#if defined(__APPLE__)
#include <mach-o/dyld.h>
#endif
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

/* =========================================================================
 * File Discovery
 * ========================================================================= */

static bool is_dir(const char *p) { struct stat st; return stat(p, &st) == 0 && S_ISDIR(st.st_mode); }
static bool exists(const char *p) { return access(p, F_OK) == 0; }

static size_t ends_in(const char *base, const char *ext) {
    size_t n = strlen(base), m = strlen(ext);
    return n > m && strcmp(base + n - m, ext) == 0 ? m : 0;
}

size_t lyn_source_end(const char *path) {
    const char *base = strrchr(path, '/') ? strrchr(path, '/') + 1 : path;
    size_t n = ends_in(base, LYN_EXT);
    return n ? n : ends_in(base, LYN_EXT_SHORT);
}

bool lyn_source_target(const char *dir, const char *name, const char *ext, char *out, size_t cap) {
    const char *const ENDS[] = {LYN_EXT, LYN_EXT_SHORT, ext};
    struct stat st;
    for (int i = 0; i < 3; i++) {
        if ((size_t)snprintf(out, cap, "%s/%s%s", dir, name, ENDS[i]) >= cap) return false;
        if (i < 2 && lstat(out, &st) == 0) return true;
    }
    return true;
}

/* own: a folder that lyn.json names, or one that only has source in it: everything below it counts. Otherwise dir is the
 * whole project, and the folders for other things are left out. */
static void scan_sources(const char *dir, LynVal *out_paths, bool own) {
    static const char *const OTHER[] = {"build", "data", "database", "public", "storage", "tests", NULL};
    DIR *dp = opendir(dir);
    if (!dp) return;
    struct dirent *de;
    while ((de = readdir(dp)) != NULL) {
        if (de->d_name[0] == '.' || strcmp(de->d_name, "node_modules") == 0) continue;
        char full[PATH_MAX];
        if (snprintf(full, sizeof(full), "%s/%s", dir, de->d_name) >= (int)sizeof(full)) continue;
        struct stat st;
        if (lstat(full, &st) != 0) continue;
        if (S_ISLNK(st.st_mode) && (stat(full, &st) != 0 || S_ISDIR(st.st_mode))) continue;
        if (S_ISDIR(st.st_mode)) {
            bool other = false;
            for (int i = 0; !own && OTHER[i]; i++) other = other || strcmp(de->d_name, OTHER[i]) == 0;
            if (!other) scan_sources(full, out_paths, own);
        } else if (S_ISREG(st.st_mode)) {
            if (lyn_source_end(de->d_name)) lyn_arr_push(out_paths, lyn_str(full));
        }
    }
    closedir(dp);
}

static int cmp_str_ptr(const void *a, const void *b) {
    const LynVal *va = *(const LynVal *const *)a;
    const LynVal *vb = *(const LynVal *const *)b;
    return strcmp(lyn_as_str(va, ""), lyn_as_str(vb, ""));
}

/* In order, each path once (one source folder can be inside another) */
static void sort_once(LynVal *paths) {
    if (!paths || paths->type != LYN_ARR || paths->u.a.len < 2) return;
    qsort(paths->u.a.items, paths->u.a.len, sizeof(LynVal *), cmp_str_ptr);
    size_t w = 1;
    for (size_t i = 1; i < paths->u.a.len; i++) {
        if (strcmp(lyn_as_str(paths->u.a.items[i], ""), lyn_as_str(paths->u.a.items[w - 1], "")) == 0) lyn_free(paths->u.a.items[i]);
        else paths->u.a.items[w++] = paths->u.a.items[i];
    }
    paths->u.a.len = w;
}

void lyn_project_sources(const LynPaths *p, LynVal *out_paths) {
    if (!p->nsources) scan_sources(p->root, out_paths, false);
    for (size_t i = 0; i < p->nsources; i++) scan_sources(p->sources[i], out_paths, true);
    sort_once(out_paths);
}

/* =========================================================================
 * Where the parts of a project are (lyn.json, docs/project-structure.md)
 * ========================================================================= */

/* A path of lyn.json: relative to the project, or absolute */
static void project_path(const char *root, const char *v, char *out, size_t cap) {
    while (v[0] == '.' && v[1] == '/') v += 2;
    if (*v == '/') snprintf(out, cap, "%s", v);
    else snprintf(out, cap, "%s/%s", root, strcmp(v, ".") == 0 ? "" : v);
    size_t n = strlen(out);
    while (n > 1 && out[n - 1] == '/') out[--n] = '\0';
}

static bool g_quiet;
void lyn_paths_quiet(void) { g_quiet = true; }

/* Once per process for each project and message */
static void notice(const char *root, const char *msg) {
    static pthread_mutex_t mu = PTHREAD_MUTEX_INITIALIZER;
    static LynVal *seen = NULL;
    if (g_quiet) return;
    char key[4600];
    snprintf(key, sizeof(key), "%s|%s", root, msg);
    pthread_mutex_lock(&mu);
    if (!seen) seen = lyn_obj();
    bool first = !lyn_obj_has(seen, key);
    if (first) lyn_obj_set_bool(seen, key, true);
    pthread_mutex_unlock(&mu);
    if (first) fprintf(stderr, "[lyn] %s\n", msg);
}

static void add_error(LynVal *errors, const char *code, const char *file, int64_t line, const char *msg);

/* Some Windows editors put a BOM before the text */
static const char *after_bom(const char *text) { return strncmp(text, "\xEF\xBB\xBF", 3) == 0 ? text + 3 : text; }

/* The line of lyn.json a key is on */
static int64_t key_line(const char *json, const char *key) {
    char quoted[64];
    snprintf(quoted, sizeof(quoted), "\"%s\"", key);
    const char *at = json ? strstr(json, quoted) : NULL;
    int64_t line = 1;
    for (const char *p = json; at && p < at; p++) line += *p == '\n';
    return line;
}

/* "file:app.sqlite" or "sqlite:///x" as "database": SQLite would make a folder of that name */
static bool is_address(const char *db) { return strncmp(db, "file:", 5) == 0 || strncmp(db, "sqlite:", 7) == 0 || strstr(db, "://"); }

/* A key of lyn.json that holds something else than it takes, by its name. lynh check takes it for an error; the server says
 * it, uses the default, and the rest counts. Only "sources" is an error there too: an app without some of its files would
 * run without its sign-in and access rules. */
static int lyn_edit_distance(const char *a, const char *b) {
    size_t n = strlen(a), m = strlen(b);
    if (n > 60 || m > 60) return 99;
    int d[62] = {0}, old[62] = {0}, prev, up; /* old: the row before the last one, for two letters that changed places */
    for (size_t j = 0; j <= m; j++) d[j] = (int)j;
    for (size_t i = 1; i <= n; i++) {
        int older[62];
        memcpy(older, old, sizeof(old));
        memcpy(old, d, sizeof(old));
        prev = d[0];
        d[0] = (int)i;
        for (size_t j = 1; j <= m; j++) {
            up = d[j];
            int same = prev + (tolower((unsigned char)a[i - 1]) != tolower((unsigned char)b[j - 1]));
            int v = d[j] + 1 < d[j - 1] + 1 ? d[j] + 1 : d[j - 1] + 1;
            d[j] = same < v ? same : v;
            if (i > 1 && j > 1 && tolower((unsigned char)a[i - 1]) == tolower((unsigned char)b[j - 2]) && tolower((unsigned char)a[i - 2]) == tolower((unsigned char)b[j - 1]) && older[j - 2] + 1 < d[j]) d[j] = older[j - 2] + 1;
            prev = up;
        }
    }
    return d[m];
}

static void check_types(const char *root, const LynVal *config, const char *json, bool check, LynVal *errors) {
    static const struct { const char *in, *key, *takes, *kinds; } KEYS[] = { /* kinds: s text, b true/false, f false, l a list, o an object, n a port */
        {NULL, "name", "text", "s"}, {NULL, "sources", "a list of folders", "slo"}, {NULL, "pages", "a folder, or false for none", "sf"},
        {NULL, "components", "a folder", "s"}, {NULL, "extension", "\"" LYN_EXT_NAME "\" or \"" LYN_EXT_SHORT_NAME "\"", "s"}, {NULL, "public", "a folder", "s"}, {NULL, "cache", "a folder", "s"},
        {NULL, "navigation", "\"spa\" or \"mpa\"", "s"}, {NULL, "database", "a file, or \":memory:\"", "s"},
        {NULL, "db", "a file, or \":memory:\"", "s"}, {NULL, "migrations", "a folder", "s"}, {NULL, "port", "a whole number from 0 to 65535", "n"},
        {NULL, "lang", "text", "s"}, {NULL, "sessionCookie", "text", "s"}, {NULL, "auth", "an object", "o"}, {NULL, "admin", "an object", "o"}, {"auth", "table", "text", "s"}, {"auth", "id", "text", "s"},
        {"admin", "title", "text", "s"}, {"admin", "permission", "text", "s"},
        {"admin", "autoDiscover", "true or false", "b"}, {"admin", "includeAll", "true or false", "b"}, {NULL, NULL, NULL, NULL}};
    char msg[300];
    for (int i = 0; KEYS[i].key; i++) {
        const LynVal *v = lyn_obj_get(KEYS[i].in ? lyn_obj_get(config, KEYS[i].in) : config, KEYS[i].key);
        if (!v || v->type == LYN_NULL) continue;
        const char *k = KEYS[i].kinds;
        bool ok = (v->type == LYN_STR && strchr(k, 's')) || (v->type == LYN_ARR && strchr(k, 'l')) || (v->type == LYN_OBJ && strchr(k, 'o'))
               || (v->type == LYN_BOOL && (strchr(k, 'b') || (!v->u.b && strchr(k, 'f')))) || (v->type == LYN_INT && v->u.i >= 0 && v->u.i <= 65535 && strchr(k, 'n'));
        for (size_t j = 0; ok && v->type == LYN_ARR && j < v->u.a.len; j++) ok = v->u.a.items[j]->type == LYN_STR;
        if (ok && strcmp(KEYS[i].key, "navigation") == 0) ok = !v->u.s.len || strcmp(v->u.s.ptr, "spa") == 0 || strcmp(v->u.s.ptr, "mpa") == 0 || strcmp(v->u.s.ptr, "ssr") == 0; /* "ssr" is "mpa" */
        if (ok && strcmp(KEYS[i].key, "extension") == 0) ok = strcmp(v->u.s.ptr, LYN_EXT_NAME) == 0 || strcmp(v->u.s.ptr, LYN_EXT_SHORT_NAME) == 0;
        if (ok) continue;
        char file[PATH_MAX + 16];
        snprintf(file, sizeof(file), "%s/lyn.json", root);
        bool stops = check || strcmp(KEYS[i].key, "sources") == 0;
        snprintf(msg, sizeof(msg), "%s\"%s%s%s\" has to be %s%s", stops ? "" : "lyn.json: ", KEYS[i].in ? KEYS[i].in : "", KEYS[i].in ? "." : "", KEYS[i].key, KEYS[i].takes,
                 stops ? "" : v->type == LYN_ARR && strchr(k, 'l') ? ": what isn't text in it is left out" : ": it is ignored");
        if (stops) add_error(errors, "CONFIG", file, key_line(json, KEYS[i].key), msg);
        else notice(root, msg);
    }
    for (size_t k = 0; k < config->u.o.len; k++) { /* another tool's key is none of our business; one that is nearly ours is a slip */
        const char *said = config->u.o.entries[k].key, *near = NULL;
        bool ours = false;
        for (int i = 0; KEYS[i].key && !ours; i++) if (!KEYS[i].in) {
            ours = strcmp(said, KEYS[i].key) == 0;
            if (!ours && strlen(said) > 3 && lyn_edit_distance(said, KEYS[i].key) <= 2) near = KEYS[i].key;
        }
        if (ours || !near) continue;
        snprintf(msg, sizeof(msg), "lyn.json: there is no \"%.80s\". Did you mean \"%s\"?", said, near);
        notice(root, msg);
    }
    const LynVal *src = lyn_obj_get(config, "sources");
    if (src && (src->type == LYN_ARR ? src->u.a.len : src->type == LYN_OBJ ? src->u.o.len : 0) > LYN_MAX_SOURCES) {
        snprintf(msg, sizeof(msg), "lyn.json: \"sources\" takes %d folders: the ones after them are ignored", LYN_MAX_SOURCES);
        notice(root, msg);
    }
    const char *db = lyn_obj_get_str(config, "database", lyn_obj_get_str(config, "db", ""));
    if (is_address(db)) {
        char file[PATH_MAX + 16];
        snprintf(file, sizeof(file), "%s/lyn.json", root);
        add_error(errors, "CONFIG", file, key_line(json, *lyn_obj_get_str(config, "database", "") ? "database" : "db"), "\"database\" takes the path of a file, such as \"database/app.sqlite\", not an address");
    }
    if (*lyn_obj_get_str(config, "db", "") && *lyn_obj_get_str(config, "database", "")) notice(root, "lyn.json: \"db\" is ignored, because \"database\" is there too");
}

void lyn_paths_resolve(const char *root, const LynVal *config, LynPaths *p, bool notices) {
    char tmp[PATH_MAX + 64];
    memset(p, 0, sizeof(*p));
    snprintf(p->root, sizeof(p->root), "%s", root);
    size_t rl = strlen(p->root);
    while (rl > 1 && p->root[rl - 1] == '/') p->root[--rl] = '\0';
    root = p->root;
    LynVal *own = NULL;
    if (!config) {
        snprintf(tmp, sizeof(tmp), "%s/lyn.json", root);
        char *raw = lyn_read_file_alloc(tmp, NULL);
        own = raw ? lyn_json_parse(after_bom(raw), NULL, 0) : NULL;
        free(raw);
        config = own;
    }
    if (config && config->type != LYN_OBJ) config = NULL;
#define SOURCE(v) do { if (*(v) && p->nsources < LYN_MAX_SOURCES) project_path(root, v, p->sources[p->nsources++], sizeof(p->sources[0])); } while (0)
#define KEY(k, dflt, out) do { const char *v_ = lyn_obj_get_str(config, k, ""); project_path(root, *v_ ? v_ : dflt, out, sizeof(out)); } while (0)

    /* sources: a list of folders, or {"folder": "namespace"} (a source file says its own namespace) */
    const LynVal *src = lyn_obj_get(config, "sources");
    if (src && src->type == LYN_ARR) for (size_t i = 0; i < src->u.a.len; i++) SOURCE(lyn_as_str(lyn_arr_get(src, i), ""));
    else if (src && src->type == LYN_OBJ) for (size_t i = 0; i < src->u.o.len; i++) SOURCE(src->u.o.entries[i].key);
    else if (src && src->type == LYN_STR) SOURCE(src->u.s.ptr);

    const LynVal *pages = lyn_obj_get(config, "pages");
    if (!(pages && pages->type == LYN_BOOL && !pages->u.b)) {
        KEY("pages", "ui/pages", p->pages);
        static const char *const OTHER[] = {"ui/pages", "src/pages", NULL};
        for (int i = 0; !exists(p->pages) && OTHER[i]; i++) {
            snprintf(tmp, sizeof(tmp), "%s/%s", root, OTHER[i]);
            if (!exists(tmp)) continue;
            snprintf(p->pages, sizeof(p->pages), "%s", tmp);
            if (notices && i == 1) notice(root, "src/pages is now ui/pages: move the folder, or say \"pages\": \"src/pages\" in lyn.json");
        }
    }
    KEY("components", "ui/components", p->components);
    snprintf(tmp, sizeof(tmp), "%s/ui/components", root);
    if (!lyn_obj_has(config, "components") && !exists(p->components) && exists(tmp)) snprintf(p->components, sizeof(p->components), "%s", tmp);
    KEY("public", "public", p->public_dir);
    KEY("cache", ".lyn-cache", p->cache);

    KEY("migrations", "database/migrations", p->migrations);
    snprintf(tmp, sizeof(tmp), "%s/migrations", root);
    if (!lyn_obj_has(config, "migrations") && !is_dir(p->migrations) && is_dir(tmp)) {
        snprintf(p->migrations, sizeof(p->migrations), "%s", tmp);
        if (notices) notice(root, "migrations/ is now database/migrations/: move the folder, or say \"migrations\": \"migrations\" in lyn.json");
    }

    const char *db = lyn_obj_get_str(config, "database", "");
    if (!*db && *lyn_obj_get_str(config, "db", "")) {
        db = lyn_obj_get_str(config, "db", "");
        if (notices) notice(root, "lyn.json: \"db\" is now \"database\"");
    }
    if (*db && strcmp(db, ":memory:") != 0) project_path(root, db, p->database, sizeof(p->database));

    const char *nav = lyn_obj_get_str(config, "navigation", "mpa");
    snprintf(p->navigation, sizeof(p->navigation), "%s", strcmp(nav, "spa") == 0 ? "spa" : "mpa");
    snprintf(p->ext, sizeof(p->ext), "%s", strcmp(lyn_obj_get_str(config, "extension", ""), LYN_EXT_SHORT_NAME) == 0 ? LYN_EXT_SHORT : LYN_EXT);
    int64_t port = lyn_obj_get_int(config, "port", 8080);
    p->port = port >= 0 && port <= 65535 ? (int)port : -1;

    /* What the app writes as it runs: storage/ and the cache folder; data/ of older projects while it is there */
    bool old = false;
#define WRITES(was, out, where, name) do { \
        snprintf(tmp, sizeof(tmp), "%s/data/" was, root); \
        if (exists(tmp)) { snprintf(out, sizeof(out), "%s", tmp); old = true; } \
        else snprintf(out, sizeof(out), "%s/" name, where); } while (0)
    WRITES("storage", p->storage, root, "storage");
    WRITES("cache", p->file_cache, p->cache, "data");
    WRITES("mail.log", p->mail_log, p->cache, "mail.log");
    if (old && notices) notice(root, "data/ is now storage/ (uploaded files) and .lyn-cache/ (cache, mail.log): move what is in it; data/ is used while it is there");
#undef WRITES
#undef KEY
#undef SOURCE
    lyn_free(own);
}

const char *lyn_paths_rel(const LynPaths *p, const char *abs_path) {
    if (!p || !abs_path) return abs_path ? abs_path : "";
    size_t rl = strlen(p->root);
    return strncmp(abs_path, p->root, rl) == 0 && abs_path[rl] == '/' ? abs_path + rl + 1 : abs_path;
}

static LynPaths *paths_of(const char *root, const LynVal *config, bool notices) {
    LynPaths *p = (LynPaths *)malloc(sizeof(LynPaths));
    lyn_paths_resolve(root, config, p, notices);
    return p;
}

/* =========================================================================
 * Route Discovery & Helpers
 * ========================================================================= */

static char *mask_message(const void *env, const char *text) { return lyn_mask_message((const LynEnv *)env, text); }

static void db_table_live_hook(const char *table, bool is_write, void *ud) {
    LynApp *app = (LynApp *)ud;
    if (is_write && app) {
        char ch[96];
        snprintf(ch, sizeof(ch), "table:%s", table);
        LynVal *ev = lyn_obj();
        lyn_obj_set_str(ev, "table", table);
        lyn_live_emit(&app->live, ch, ev);
        lyn_free(ev);
    }
}

static void add_error(LynVal *errors, const char *code, const char *file, int64_t line, const char *msg) {
    LynVal *e = lyn_obj();
    lyn_obj_set_str(e, "code", code);
    if (file && *file) { lyn_obj_set_str(e, "file", file); lyn_obj_set_int(e, "line", line); }
    lyn_obj_set_str(e, "message", msg);
    lyn_arr_push(errors, e);
}

static bool under(const char *dir, const char *path) { size_t n = strlen(dir); return strncmp(path, dir, n) == 0 && path[n] == '/'; }

#define EACH(list) for (size_t k = 0; k < lyn_arr_len(list); k++)
#define S(o, key) lyn_obj_get_str(o, key, "")
/* What one file has goes to where the server looks for it */
static void add_file(LynApp *app, const LynVal *ast) {
    const LynVal *comps = lyn_obj_get(ast, "components"), *fns = lyn_obj_get(ast, "functions"), *l = lyn_obj_get(ast, "endpoints");
    EACH(comps) {
        const LynVal *c = lyn_arr_get(comps, k);
        lyn_obj_set(app->components, S(c, "name"), lyn_clone(c));
        if (lyn_obj_get_bool(c, "is_reactive", false)) lyn_obj_set(app->comp_js, S(c, "name"), lyn_clone(c));
    }
    EACH(fns) {
        const LynVal *f = lyn_arr_get(fns, k);
        lyn_obj_set(app->functions, S(f, "name"), lyn_clone(f));
        if (lyn_obj_get_bool(f, "browser", false)) lyn_obj_set_str(app->rpc, S(f, "wire"), S(f, "name"));
    }
    EACH(l) lyn_arr_push(app->endpoints, lyn_clone(lyn_arr_get(l, k)));
    l = lyn_obj_get(ast, "inits");
    EACH(l) lyn_arr_push(app->inits, lyn_str(S(lyn_arr_get(l, k), "name")));
    l = lyn_obj_get(ast, "jobs");
    EACH(l) lyn_obj_set_str(app->jobs, S(lyn_arr_get(l, k), "type"), S(lyn_arr_get(l, k), "fn"));
    l = lyn_obj_get(ast, "scheduled");
    EACH(l) {
        const LynVal *x = lyn_arr_get(l, k);
        lyn_schedule_add(&app->schedule, S(x, "fn"), S(x, "cron"));
        if (lyn_obj_has(x, "problem")) fprintf(stderr, "[lyn] %s:%lld: %s\n", lyn_paths_rel(app->paths, S(x, "file")), (long long)lyn_obj_get_int(x, "line", 1), S(x, "problem"));
    }
    l = lyn_obj_get(ast, "admin");
    EACH(l) lyn_arr_push(app->admin_items, lyn_clone(lyn_arr_get(l, k)));
    l = lyn_obj_get(ast, "permissionUses");
    EACH(l) lyn_arr_push(app->permission_uses, lyn_clone(lyn_arr_get(l, k)));
    l = lyn_obj_get(ast, "permissions");
    EACH(l) {
        const LynVal *x = lyn_arr_get(l, k);
        const char *key = lyn_as_str(lyn_arr_get(lyn_obj_get(x, "_args"), 0), "");
        if (*key && app->perms) lyn_perms_define_perm(app->perms, key, lyn_obj_get_str(x, "group", "General"), lyn_obj_get_str(x, "label", key));
    }
}

/* What lynh made of the sources: app.json beside this program says what is in the app */
static bool load_made(LynApp *app, const char *json, LynVal *errors) {
    char why[256];
    char *raw = lyn_read_file_alloc(json, NULL);
    app->manifest = raw ? lyn_json_parse_ex(raw, strlen(raw), LYN_HS_MOST, LYN_JSON_MAX_DEPTH, NULL, 0) : NULL;
    free(raw);
    const LynVal *files = lyn_obj_get(app->manifest, "files");
    if (!files || files->type != LYN_ARR) { add_error(errors, "FILE", json, 1, "This file can't be read. Build the app again"); return false; }
    if (strcmp(lyn_obj_get_str(app->manifest, "lyn", ""), LYN_HS_VERSION) != 0) { add_error(errors, "FILE", json, 1, "This app was built with another version of Lyn Haskell. Build it again"); return false; }
    app->built = lyn_obj_get_bool(app->manifest, "built", false);
    EACH(files) add_file(app, lyn_arr_get(files, k));
    lyn_free(app->routes);
    app->routes = lyn_clone(lyn_obj_get(app->manifest, "routes"));
    app->last_compile = lyn_clone(lyn_obj_get(app->manifest, "compile"));
    const char *l = lyn_obj_get_str(app->manifest, "layout", ""), *nf = lyn_obj_get_str(app->manifest, "notfound", "");
    app->layout_comp = *l ? lyn_strdup(l) : NULL;
    app->notfound_comp = *nf ? lyn_strdup(nf) : NULL;
    snprintf(app->code_version, sizeof(app->code_version), "%s", lyn_obj_get_str(app->manifest, "version", "built"));
    if (!lyn_hs_open(why, sizeof(why))) { add_error(errors, "LOAD", NULL, 0, why); return false; }
    return true;
}

/* The folder of this program: lynh puts app.json there, and errors.json when the sources have mistakes */
static bool beside(const char *file, char *out, size_t cap) {
    char self[PATH_MAX];
    if (!lyn_self_path(self, sizeof(self))) return false;
    char *sl = strrchr(self, '/');
    if (sl) *sl = '\0';
    return snprintf(out, cap, "%s/%s", self, file) < (int)cap;
}


static void open_mailer(LynApp *app) {
    const char *driver = lyn_env_get(&app->env, "MAIL_DRIVER", lyn_env_is_prod(&app->env) ? "none" : "log");
    if (strcmp(driver, "smtp") == 0)
        lyn_mailer_init_smtp(&app->mailer, lyn_env_get(&app->env, "SMTP_HOST", "127.0.0.1"), atoi(lyn_env_get(&app->env, "SMTP_PORT", "25")));
    else if (strcmp(driver, "log") == 0) {
        lyn_mailer_init_log(&app->mailer, app->paths->mail_log);
    } else if (strcmp(driver, "fake") == 0) lyn_mailer_init_fake(&app->mailer); /* for tests: kept in memory, never sent */
    else {
        if (strcmp(driver, "none") != 0) fprintf(stderr, "[lyn] MAIL_DRIVER=%s isn't log, smtp, fake or none: no mail is sent\n", driver);
        lyn_mailer_init_none(&app->mailer);
    }
}

static void open_cache(LynApp *app) {
    const char *driver = lyn_env_get(&app->env, "CACHE_DRIVER", "memory");
    if (strcmp(driver, "file") == 0) lyn_cache_init_file(&app->cache, app->paths->file_cache);
    else if (strcmp(driver, "redis") == 0)
        lyn_cache_init_redis(&app->cache, lyn_env_get(&app->env, "REDIS_HOST", "127.0.0.1"), atoi(lyn_env_get(&app->env, "REDIS_PORT", "6379")));
    else {
        if (strcmp(driver, "memory") != 0) fprintf(stderr, "[lyn] CACHE_DRIVER=%s isn't memory, file or redis: memory is used\n", driver);
        lyn_cache_init_mem(&app->cache);
    }
}

/* check: only compile; no database is opened, nothing of the app runs */
static LynApp *new_app(const char *root_dir, bool check, LynVal *errors) {
    LynApp *app = (LynApp *)calloc(1, sizeof(LynApp));
    char path[PATH_MAX + 64];
    app->root_dir = realpath(root_dir, path) ? lyn_strdup(path) : lyn_strdup(root_dir);
    pthread_mutex_init(&app->mu, NULL);
    char why[256] = "";
    snprintf(path, sizeof(path), "%.*s/lyn.json", PATH_MAX - 16, app->root_dir);
    char *raw = lyn_read_file_alloc(path, NULL);
    if (raw) {
        const char *json = after_bom(raw);
        why[0] = '\0';
        app->config = lyn_json_parse(json, why, sizeof(why));
        if (!app->config || app->config->type != LYN_OBJ) add_error(errors, "CONFIG", path, 1, *why ? why : "lyn.json must hold an object {...}");
        else check_types(app->root_dir, app->config, json, check, errors);
        free(raw);
    }
    if (!app->config || app->config->type != LYN_OBJ) { lyn_free(app->config); app->config = lyn_obj(); }
    app->paths = paths_of(app->root_dir, app->config, true);
    if (app->paths->port < 0) app->paths->port = 8080; /* lynh serve says so */
    lyn_env_init_in(&app->env, app->root_dir, app->paths->cache);
    if (!check && !lyn_env_validate_app_key(&app->env, why, sizeof(why))) add_error(errors, app->env.unreadable ? "ENV" : "H-05", NULL, 0, why);

    /* "database" in lyn.json, else one in memory: sessions and the queue need one */
    if (!check && !app->paths->database[0]) app->db = lyn_db_open(":memory:");
    else if (!check && !is_address(lyn_obj_get_str(app->config, "database", lyn_obj_get_str(app->config, "db", "")))) {
        snprintf(path, sizeof(path), "%s", app->paths->database);
        char *sl = strrchr(path, '/');
        if (sl && sl != path) { *sl = '\0'; lyn_mkdir_p(path); *sl = '/'; }
        app->db = lyn_db_open(path);
        if (!app->db) {
            char msg[sizeof(path) + 64];
            snprintf(msg, sizeof(msg), "The database %s %s", path, is_dir(path) ? "can't be opened: it is a folder" : "can't be opened");
            add_error(errors, "DB", NULL, 0, msg);
        }
    }
    if (app->db) {
        app->db->log_queries = !lyn_env_is_prod(&app->env);
        app->db->mask = mask_message;
        app->db->mask_with = &app->env;
        lyn_session_ensure_schema(app->db);
        lyn_db_set_hook(app->db, db_table_live_hook, app);
    }
    app->perms = lyn_perms_create(app->db);
    lyn_rl_init(&app->rl);
    open_cache(app);
    if (!check) lyn_disk_init(&app->disk, app->paths->storage, lyn_env_app_key(&app->env));
    open_mailer(app);
    lyn_live_init(&app->live);
    lyn_queue_init(&app->queue, app->db, &app->live);
    lyn_schedule_init(&app->schedule);

    app->components    = lyn_obj();
    app->comp_js       = lyn_obj();
    app->functions     = lyn_obj();
    app->rpc           = lyn_obj();
    app->jobs          = lyn_obj();
    app->routes        = lyn_arr();
    app->endpoints     = lyn_arr();
    app->admin_items   = lyn_arr();
    app->admin_groups  = lyn_obj();
    app->permission_uses = lyn_arr();
    app->inits         = lyn_arr();
    app->profiler_reqs = lyn_arr();
    return app;
}

static LynApp *load_app(const char *root_dir, bool start, LynVal **errors_out) {
    LynVal *errors = lyn_arr();
    LynApp *app = new_app(root_dir, false, errors);
    char json[PATH_MAX + 32];
    bool ok = lyn_arr_len(errors) == 0;
    const char *said = getenv("LYN_APP_ERRORS"); /* lynh dev: the file with the mistakes in the sources, while there are any */
    char *raw = ok && said ? lyn_read_file_alloc(said, NULL) : NULL;
    if (raw) {
        LynVal *l = lyn_json_parse(raw, NULL, 0);
        for (size_t i = 0; i < lyn_arr_len(l); i++) lyn_arr_push(errors, lyn_clone(lyn_arr_get(l, i)));
        lyn_free(l);
        free(raw);
        ok = false;
    }
    if (ok) ok = beside("app.json", json, sizeof(json)) && load_made(app, json, errors);
    /* -- @Init functions, one after the other; what one of them grants is what a role has */
    if (start && ok && app->perms) lyn_perms_begin_code(app->perms);
    for (size_t i = 0; start && ok && i < lyn_arr_len(app->inits); i++) {
        const char *name = lyn_as_str(lyn_arr_get(app->inits, i), "");
        LynReqCtx rc;
        LynVal *none = lyn_obj();
        lyn_req_init(&rc, app, none);
        lyn_hs_init(&rc, name);
        if (rc.err_status) {
            char msg[700];
            snprintf(msg, sizeof(msg), "%s, which runs at the start, ended: %s", name, rc.err_msg);
            add_error(errors, "INIT", NULL, 0, msg);
            ok = false;
        }
        lyn_req_free(&rc);
        lyn_free(none);
    }
    if (start && ok && app->perms) lyn_perms_end_code(app->perms);
    if (!ok) {
        if (errors_out) *errors_out = errors; else lyn_free(errors);
        lyn_app_free(app);
        return NULL;
    }

    if (errors_out) *errors_out = errors; else lyn_free(errors);
    return app;
}

LynApp *lyn_app_load(const char *root_dir, LynVal **errors_out) { return load_app(root_dir, true, errors_out); }
LynApp *lyn_app_open(const char *root_dir, LynVal **errors_out) { return load_app(root_dir, false, errors_out); }

bool lyn_self_path(char *out, size_t cap) {
#if defined(__APPLE__)
    char raw[PATH_MAX];
    uint32_t room = sizeof(raw);
    if (_NSGetExecutablePath(raw, &room) != 0) return false;
#else
    char raw[PATH_MAX];
    ssize_t n = readlink("/proc/self/exe", raw, sizeof(raw) - 1);
    if (n <= 0) return false;
    raw[n] = '\0';
#endif
    char real[PATH_MAX];
    if (!realpath(raw, real)) return false;
    return snprintf(out, cap, "%s", real) < (int)cap;
}

/* Development: an app that doesn't compile. Every page shows the errors, and reloads when a file changes. */
LynApp *lyn_app_broken(const char *root_dir, const LynVal *errors) {
    LynVal *known = lyn_arr();
    LynApp *app = new_app(root_dir, true, known);
    lyn_free(known);
    LynBuf b, text;
    lynbuf_init(&b);
    lynbuf_init(&text);
    lynbuf_puts(&b, "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\" /><title>Lyn error</title>" /* (an open page shows the text over itself, not this title: runtime/dist/hmr.js) */
                    "<meta name=\"lyn-hmr\" content=\"/_lyn/hmr\" /></head><body style=\"font-family:system-ui;margin:40px\">"
                    "<h1>This app doesn't compile</h1><pre style=\"white-space:pre-wrap\">");
    for (size_t i = 0; i < lyn_arr_len(errors); i++) {
        const LynVal *e = lyn_arr_get(errors, i);
        const char *file = lyn_obj_get_str(e, "file", "");
        if (*file) lynbuf_appendf(&text, "%s:%lld: ", file, (long long)lyn_obj_get_int(e, "line", 1));
        lynbuf_appendf(&text, "%s\n", lyn_obj_get_str(e, "message", ""));
    }
    app->error_text = lyn_mask_secrets(&app->env, text.data ? text.data : ""); /* (a source file can hold a password) */
    lynbuf_free(&text);
    lyn_html_escape_into(app->error_text, strlen(app->error_text), &b);
    lynbuf_puts(&b, "</pre>");
    static const char *const JS[] = {"lyn.js", "nav.js", "hmr.js", NULL};
    for (int i = 0; JS[i]; i++) lynbuf_appendf(&b, "<script src=\"/_lyn/assets/%s?v=%s\" data-lyn-runtime></script>", JS[i], lyn_runtime_version());
    lynbuf_puts(&b, "</body></html>\n");
    char hash[65];
    lyn_sha256_hex((const uint8_t *)b.data, b.len, hash);
    memcpy(app->code_version, hash, 16);
    app->error_page = lynbuf_steal(&b);
    return app;
}

void lyn_app_free(LynApp *app) {
    if (!app) return;
    lyn_free(app->manifest);
    lyn_free(app->inits);
    lyn_queue_free(&app->queue);
    lyn_perms_free(app->perms);
    lyn_db_close(app->db);
    lyn_env_free(&app->env);
    lyn_rl_free(&app->rl);
    lyn_cache_free(&app->cache);
    lyn_disk_free(&app->disk);
    lyn_mailer_free(&app->mailer);
    lyn_live_free(&app->live);
    lyn_schedule_free(&app->schedule);
    lyn_free(app->config);
    free(app->paths);
    lyn_free(app->last_compile);
    pthread_mutex_destroy(&app->mu);
    lyn_free(app->components);
    lyn_free(app->comp_js);
    lyn_free(app->functions);
    lyn_free(app->rpc);
    lyn_free(app->jobs);
    lyn_free(app->routes);
    lyn_free(app->endpoints);
    lyn_free(app->admin_items);
    lyn_free(app->admin_groups);
    lyn_free(app->permission_uses);
    lyn_free(app->profiler_reqs);
    free(app->layout_comp);
    free(app->notfound_comp);
    free(app->error_page);
    free(app->error_text);
    free(app->root_dir);
    free(app);
}

static bool delete_tree(const char *path, int depth) {
    struct stat st;
    if (lstat(path, &st) != 0) return errno == ENOENT;
    if (!S_ISDIR(st.st_mode)) return unlink(path) == 0;
    DIR *dp = depth < 20 ? opendir(path) : NULL;
    if (!dp) return false;
    bool ok = true;
    struct dirent *de;
    while ((de = readdir(dp))) {
        char p[PATH_MAX];
        if (strcmp(de->d_name, ".") == 0 || strcmp(de->d_name, "..") == 0) continue;
        ok = snprintf(p, sizeof(p), "%s/%s", path, de->d_name) < (int)sizeof(p) && delete_tree(p, depth + 1) && ok;
    }
    closedir(dp);
    return rmdir(path) == 0 && ok;
}

bool lyn_delete_tree(const char *path) { return delete_tree(path, 0); }

bool lyn_app_clear(const char *root_dir) {
    char root[PATH_MAX], p[PATH_MAX + 300];
    if (!realpath(root_dir, root)) return false;
    LynPaths *pp = paths_of(root, NULL, false);
    bool ok = true;
    const char *base = strrchr(pp->cache, '/');
    if (base && strcmp(base, "/.lyn-cache") == 0 && under(root, pp->cache)) ok = delete_tree(pp->cache, 0);
    else { /* a folder that lyn.json names may have other things in it: only what Lyn made goes */
        static const char *const OURS[] = {"app", "gen", "data", "studio-demos", NULL};
        for (int i = 0; OURS[i]; i++) {
            snprintf(p, sizeof(p), "%s/%s", pp->cache, OURS[i]);
            ok = delete_tree(p, 0) && ok;
        }
    }
    free(pp);
    return ok;
}

/* "my-shop" -> "My Shop" */
static void app_name_of(const char *dir, char *out, size_t cap) {
    char tmp[PATH_MAX];
    if (!realpath(dir, tmp)) snprintf(tmp, sizeof(tmp), "%s", dir); /* "." has a name too */
    size_t n = strlen(tmp), w = 0;
    while (n > 1 && tmp[n - 1] == '/') tmp[--n] = '\0';
    const char *base = strrchr(tmp, '/') ? strrchr(tmp, '/') + 1 : tmp;
    bool up = true;
    for (const char *c = base; *c && w + 1 < cap; c++) {
        if (strchr("-_ .", *c)) { if (w && out[w - 1] != ' ') out[w++] = ' '; up = true; continue; }
        if ((unsigned char)*c < 0x20 || strchr("\"\\$`", *c)) continue; /* it also goes into .env */
        out[w++] = up ? (char)toupper((unsigned char)*c) : *c;
        up = false;
    }
    while (w && out[w - 1] == ' ') w--;
    out[w] = '\0';
    if (!w) snprintf(out, cap, "My app");
}

static bool write_file(const char *path, const char *data, size_t len, int mode, char *err, size_t cap) {
    char dir[PATH_MAX];
    snprintf(dir, sizeof(dir), "%s", path);
    char *sl = strrchr(dir, '/');
    if (sl && sl != dir) { *sl = '\0'; lyn_mkdir_p(dir); }
    if (lyn_write_file_atomic(path, data, len, mode)) return true;
    snprintf(err, cap, "%s can't be written", path);
    return false;
}

/* The standard layout (docs/project-structure.md): lyn.json with every key, .env with a random APP_KEY, and the files
 * of runtime/new/ */
/* A file of a new project; its texts name the files as they end in this one */
static bool write_starter(const char *path, const LynRuntimeFile *f, const char *ext, char *err, size_t cap) {
    LynBuf b;
    lynbuf_init(&b);
    const char *at = (const char *)f->data, *end = at + f->len, *next;
    for (; (next = strstr(at, LYN_EXT)) && next < end; at = next + sizeof(LYN_EXT) - 1) {
        lynbuf_append(&b, at, (size_t)(next - at) + 1);
        lynbuf_puts(&b, ext);
    }
    lynbuf_append(&b, at, (size_t)(end - at));
    bool ok = write_file(path, b.data, b.len, 0644, err, cap);
    lynbuf_free(&b);
    return ok;
}

bool lyn_app_scaffold_new(const char *target_dir, const char *ext, char *err, size_t cap) {
    char p[PATH_MAX], name[256];
    if (!target_dir || !*target_dir) { snprintf(err, cap, "Where to? " LYN_TOOL " new <dir>"); return false; }
    if (!ext) ext = LYN_EXT_NAME;
    if (strcmp(ext, LYN_EXT_NAME) != 0 && strcmp(ext, LYN_EXT_SHORT_NAME) != 0) { snprintf(err, cap, "Unknown extension '%.100s': Lyn's source files end in " LYN_EXT " or " LYN_EXT_SHORT, ext); return false; }
    app_name_of(target_dir, name, sizeof(name));
    LynVal *nm = lyn_str(name);
    char *json_name = lyn_json_stringify(nm), *key = lyn_random_hex(32);
    lyn_free(nm);
    LynBuf cfg, env;
    lynbuf_init(&cfg);
    lynbuf_init(&env);
    lynbuf_appendf(&cfg,
        "{\n"
        "    \"name\": %s,\n"
        "    \"sources\": [\"ui\"],\n"
        "    \"pages\": \"ui/pages\",\n"
        "    \"components\": \"ui/components\",\n"
        "    \"extension\": \"%s\",\n"
        "    \"public\": \"public\",\n"
        "    \"cache\": \".lyn-cache\",\n"
        "    \"navigation\": \"spa\",\n"
        "    \"database\": \"database/app.sqlite\",\n"
        "    \"migrations\": \"database/migrations\",\n"
        "    \"port\": 8080\n"
        "}\n", json_name, ext);
    lynbuf_appendf(&env, "APP_ENV=development\nAPP_KEY=%s\nAPP_NAME=\"%s\"\n", key, name);
    free(json_name);
    free(key);
    bool ok = true;
    for (int writing = 0; writing < 2 && ok; writing++) { /* first look, so nothing half-made stays behind */
        for (int i = -2; ok; i++) {
            const LynRuntimeFile *f = i < 0 ? NULL : &lyn_runtime_files[i];
            if (f && !f->name) break;
            if (f && strncmp(f->name, "new/", 4) != 0) continue;
            const char *file = i == -2 ? "lyn.json" : i == -1 ? ".env" : strcmp(f->name, "new/gitignore") == 0 ? ".gitignore" : f->name + 4;
            const size_t end = lyn_source_end(file);
            if (snprintf(p, sizeof(p), "%s/%.*s%s%s", target_dir, (int)(strlen(file) - end), file, end ? "." : "", end ? ext : "") >= (int)sizeof(p)) { snprintf(err, cap, "The path is too long"); ok = false; }
            else if (!writing && access(p, F_OK) == 0) { snprintf(err, cap, "%s is already there", p); ok = false; }
            else if (writing) ok = i == -2 ? write_file(p, cfg.data, cfg.len, 0644, err, cap) : i == -1 ? write_file(p, env.data, env.len, 0600, err, cap)
                                 : write_starter(p, f, ext, err, cap);
        }
    }
    lynbuf_free(&cfg);
    lynbuf_free(&env);
    return ok;
}
