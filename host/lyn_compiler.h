#ifndef LYN_COMPILER_H
#define LYN_COMPILER_H

/* What the host asks the compiler, which is a program of its own (lyn_tool.c) */
#include "lyn_val.h"
#include <stdbool.h>
#include <stddef.h>

typedef struct {
    LynVal *ast;       /* { file, components[], functions[], ... } */
    bool    ok;
    LynVal *errors;    /* array of { file, line, col, code, message } */
} LynCompileResult;

LynCompileResult  *lyn_compile_source(const char *source, const char *filename);
LynCompileResult **lyn_compile_files(const char *root, const char *const *paths, const char *const *sources, size_t n);
void               lyn_compile_free(LynCompileResult *res);

#endif /* LYN_COMPILER_H */
