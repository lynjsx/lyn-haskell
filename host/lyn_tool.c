/* What Studio asks the compiler: lynh, which lynh dev names in LYN_TOOL_PATH. It runs as a program of its own; an app in
 * production has none, and Studio isn't there either. */
#define _DARWIN_C_SOURCE
#define _DEFAULT_SOURCE
#define _POSIX_C_SOURCE 200809L
#include "lyn_compiler.h"
#include "lyn_project.h"
#include "lyn_hs.h"
#include "lyn_lang.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

/* Runs lynh with these words and in on its stdin; what it prints is JSON, or NULL */
static LynVal *ask(const char *root, const char *what, const char *arg, const char *in) {
    const char *tool = getenv("LYN_TOOL_PATH");
    int i[2], o[2];
    if (!tool || !*tool || pipe(i) != 0) return NULL;
    if (pipe(o) != 0) { close(i[0]); close(i[1]); return NULL; }
    fflush(NULL);
    pid_t pid = fork();
    if (pid == 0) {
        dup2(i[0], 0);
        dup2(o[1], 1);
        for (int fd = 3; fd < 1024; fd++) close(fd);
        execl(tool, LYN_TOOL, what, root, arg, (char *)NULL);
        _exit(127);
    }
    close(i[0]);
    close(o[1]);
    size_t n = in ? strlen(in) : 0;
    for (size_t at = 0; pid > 0 && at < n;) { ssize_t w = write(i[1], in + at, n - at); if (w > 0) at += (size_t)w; else if (errno != EINTR) break; }
    close(i[1]);
    LynBuf b;
    lynbuf_init(&b);
    char buf[8192];
    for (ssize_t got; pid > 0 && ((got = read(o[0], buf, sizeof(buf))) > 0 || (got < 0 && errno == EINTR));) if (got > 0) lynbuf_append(&b, buf, (size_t)got);
    close(o[0]);
    int st = 0;
    while (pid > 0 && waitpid(pid, &st, 0) < 0 && errno == EINTR) { }
    LynVal *v = b.data ? lyn_json_parse_ex(b.data, b.len, LYN_HS_MOST, LYN_JSON_MAX_DEPTH, NULL, 0) : NULL;
    lynbuf_free(&b);
    return v;
}

static LynCompileResult *result(LynVal *v) {
    LynCompileResult *r = calloc(1, sizeof(*r));
    r->ast = v ? lyn_clone(lyn_obj_get(v, "ast")) : NULL;
    r->errors = v && lyn_obj_get(v, "errors") ? lyn_clone(lyn_obj_get(v, "errors")) : lyn_arr();
    if (!v) {
        LynVal *e = lyn_obj();
        lyn_obj_set_int(e, "line", 1);
        lyn_obj_set_str(e, "message", "The compiler isn't here: start the app with " LYN_TOOL " dev");
        lyn_arr_push(r->errors, e);
    }
    r->ok = lyn_arr_len(r->errors) == 0;
    lyn_free(v);
    return r;
}

LynCompileResult *lyn_compile_source(const char *source, const char *filename) { return result(ask(".", "ast", filename, source)); }

/* sources[at] != NULL: that file as it would be. Each result has the mistakes of its file */
LynCompileResult **lyn_compile_files(const char *root, const char *const *paths, const char *const *sources, size_t n) {
    LynCompileResult **res = calloc(n + 1, sizeof(*res));
    for (size_t i = 0; i < n; i++) res[i] = sources && sources[i] ? result(ask(root, "ast", paths[i], sources[i])) : result(lyn_obj());
    return res;
}
void lyn_compile_free(LynCompileResult *res) { if (res) { lyn_free(res->ast); lyn_free(res->errors); free(res); } }

LynVal *lyn_app_graph(const char *root_dir, const LynVal *config) {
    (void)config;
    LynVal *g = ask(root_dir, "graph", "--json", NULL);
    if (g) return g;
    g = lyn_obj();
    lyn_obj_set(g, "components", lyn_arr());
    lyn_obj_set(g, "contexts", lyn_arr());
    lyn_obj_set(g, "problems", lyn_arr());
    return g;
}
LynVal *lyn_project_check(const char *root_dir) {
    LynVal *g = ask(root_dir, "check", "--json", NULL);
    if (g) return g;
    g = lyn_obj();
    lyn_obj_set_int(g, "files", 0);
    lyn_obj_set(g, "problems", lyn_arr());
    lyn_obj_set(g, "checked", lyn_arr());
    return g;
}
