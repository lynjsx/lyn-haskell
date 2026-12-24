#ifndef LYN_HS_H
#define LYN_HS_H

/* Between the server, which is C, and the app, which is Haskell: calls the app's functions and answers what it asks
 * for (lib/Lyn/Host.hs). Both ways a name and JSON, so that nothing depends on how GHC keeps its values. */

#include "lyn_eval.h"

enum { LYN_HS_MOST = 64 * 1024 * 1024 }; /* the longest JSON between the two */

/* What a compiled app has (the main.c that lynh writes for it) */
typedef struct {
    void  (*start)(void);  /* starts Haskell; after fork(), never before */
    char *(*call)(const char *kind, const char *name, const char *json, size_t n, int seconds, int *status);
} LynHsApp;
extern const LynHsApp *lyn_hs_app;

int  lyn_main(int argc, char **argv);

bool lyn_hs_open(char *err, size_t cap);

/* Each runs one function of the app. After an exception rc->err_status is set and the result is NULL. */
char   *lyn_hs_comp(LynReqCtx *rc, const char *name, const LynVal *props, const char *children);
LynVal *lyn_hs_fn(LynReqCtx *rc, const char *name, const LynVal *args);
LynVal *lyn_hs_endpoint(LynReqCtx *rc, const char *name);
LynVal *lyn_hs_job(LynReqCtx *rc, const char *name, const LynVal *payload, int64_t id, const char *lease);
void    lyn_hs_init(LynReqCtx *rc, const char *name);

/* For how many seconds the oldest call that still runs has been running, and its thread */
long      lyn_hs_busy(void);
pthread_t lyn_hs_who(void);

#endif
