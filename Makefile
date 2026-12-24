# Lyn Haskell: make, make test, make check-demos, make clean. The server is C (host/); the compiler, the language server and
# the command lynh are Haskell (compiler/), and so is what apps import (lib/).
CC        ?= cc
GHC       ?= ghc
GHC_PKG   ?= $(dir $(shell command -v $(GHC)))ghc-pkg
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

all: bin/lynh runtime/dist/haskell.js host

# What apps import, as a package of GHC's
$(O)/ghc-libdir: $(LIB_SRCS) lib/package.sh
	GHC=$(GHC) GHC_PKG=$(GHC_PKG) sh lib/package.sh

TOOL_FLAGS := -j2 --make -O1 -threaded -rtsopts "-with-rtsopts=-A32m" -package ghc -package unix -package process -icompiler -ilib -outputdir $(O)/tool -XGHC2021 -XLambdaCase -XOverloadedRecordDot \
  -XDuplicateRecordFields -XNoFieldSelectors -XDerivingStrategies -XDefaultSignatures -XDeriveAnyClass -Wall -Wno-unused-top-binds -Wno-incomplete-uni-patterns -Wno-incomplete-record-updates \
  -Wno-name-shadowing -Wno-x-partial -Wno-missing-export-lists -Wno-unused-do-bind -Wno-ambiguous-fields -Wno-type-defaults -Wno-unused-imports -Wno-orphans

# The command, with the compiler and the language server in it
bin/lynh: $(TOOL_SRCS) $(O)/ghc-libdir
	@mkdir -p bin $(O)/tool
	$(GHC) $(TOOL_FLAGS) -v1 compiler/Main.hs -o $@
	@touch $@

# The browser's part: the runtime in rt/ and what of lib/ runs there too, by the same compiler as the apps
runtime/dist/haskell.js: bin/lynh $(shell find rt -type f)
	rm -rf $(O)/rt
	./bin/lynh runtime

host: $(O)/liblynhost.a $(O)/lyn-host

$(O)/obj/%.o: host/%.c $(C_HDRS)
	@mkdir -p $(O)/obj
	$(CC) $(CFLAGS) -c $< -o $@

$(O)/embed: host/tools/embed.c
	@mkdir -p $(O)
	$(CC) -O2 -std=c11 -Wall -Wextra $< -o $@

$(O)/obj/lyn_runtime_files.c: $(O)/embed $(RUNTIME) runtime/dist/haskell.js
	@mkdir -p $(O)/obj
	./$(O)/embed $(RUNTIME) > $@.tmp && mv $@.tmp $@

$(O)/obj/lyn_runtime_files.o: $(O)/obj/lyn_runtime_files.c host/lyn_runtime_files.h
	$(CC) $(CFLAGS) -c $< -o $@

$(O)/liblynhost.a: $(C_OBJS)
	rm -f $@
	ar rcs $@ $(C_OBJS)

$(O)/lyn-host: host/tools/host_main.c $(O)/liblynhost.a
	$(CC) $(CFLAGS) $< $(O)/liblynhost.a $(LDFLAGS) -o $@

test: all
	node tests/all.mjs

check-demos: all
	@for d in examples/*/; do ./bin/lynh check $$d || exit 1; done

clean:
	rm -rf $(O)/lib $(O)/tool $(O)/rt $(O)/obj $(O)/db $(O)/tmp $(O)/ghc-libdir $(O)/liblynhost.a $(O)/lyn-host $(O)/embed bin/lynh
