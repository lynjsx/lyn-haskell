# Lyn Haskell: make, make test, make check-demos, make clean. The server is C (host/); the compiler, the language server and
# the command lynh are Haskell (compiler/), and so is what apps import (lib/).
CC        ?= cc
GHC       ?= ghc
SDK_INC   := $(shell xcrun --show-sdk-path 2>/dev/null)/usr/include
CFLAGS    := -O2 -std=c11 -Wall -Wextra -Wno-unused-parameter -Ihost $(if $(wildcard $(SDK_INC)/sqlite3.h),-I$(SDK_INC),)
LDFLAGS   := -lsqlite3 -lm -lpthread
O         := build
C_SRCS    := $(wildcard host/*.c)
C_OBJS    := $(patsubst host/%.c,$(O)/obj/%.o,$(C_SRCS)) $(O)/obj/lyn_runtime_files.o
C_HDRS    := $(wildcard host/*.h)
RUNTIME   := $(sort $(shell find runtime -type f ! -name .DS_Store))
LIB_SRCS  := $(shell find lib -name '*.hs')
TOOL_SRCS := $(shell find compiler -name '*.hs')

.PHONY: all host clean test check-demos

all: bin/lynh

host: $(O)/liblynhost.a $(O)/lyn-host

$(O)/obj/%.o: host/%.c $(C_HDRS)
	@mkdir -p $(O)/obj
	$(CC) $(CFLAGS) -c $< -o $@

$(O)/embed: host/tools/embed.c
	@mkdir -p $(O)
	$(CC) -O2 -std=c11 -Wall -Wextra $< -o $@

$(O)/obj/lyn_runtime_files.c: $(O)/embed $(RUNTIME)
	@mkdir -p $(O)/obj
	./$(O)/embed $(RUNTIME) > $@.tmp && mv $@.tmp $@

$(O)/obj/lyn_runtime_files.o: $(O)/obj/lyn_runtime_files.c host/lyn_runtime_files.h
	$(CC) $(CFLAGS) -c $< -o $@

$(O)/liblynhost.a: $(C_OBJS)
	rm -f $@
	ar rcs $@ $(C_OBJS)

$(O)/lyn-host: host/tools/host_main.c $(O)/liblynhost.a
	$(CC) $(CFLAGS) $< $(O)/liblynhost.a $(LDFLAGS) -o $@
