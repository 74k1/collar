# collar — Minimal single-shell Scheme TUI agent harness
# Built with CHICKEN Scheme 5 -> native ELF binary.

CSC ?= csc
CC  ?= cc
BUILD_DIR ?= build

# Compile-time default paths for curl and bash (overridden by Nix).
COLLAR_DEFAULT_CURL ?= curl
COLLAR_DEFAULT_BASH ?= bash

# Version from VERSION ("<major>.<minor>.<patch>"), suffixed with +g<sha>[-dirty]
# when built from a git checkout. Nix passes COLLAR_VERSION from flake self.shortRev.
COLLAR_VERSION ?= $(shell \
	base=$$(tr -d ' \t\r\n' < VERSION 2>/dev/null || printf '0.6.0'); \
	sha=$$(git rev-parse --short=7 HEAD 2>/dev/null || true); \
	if [ -n "$$sha" ]; then \
		dirty=$$(git status --porcelain --untracked-files=no 2>/dev/null); \
		if [ -n "$$dirty" ]; then printf '%s+g%s-dirty' "$$base" "$$sha"; else printf '%s+g%s' "$$base" "$$sha"; fi; \
	else \
		printf '%s' "$$base"; \
	fi)

# CHICKEN 5.4: with -block, the leaf optimization in -O3 can underallocate.
# Let the runtime size the heap. Resizing at toplevel invalidates the exit continuation.
CSC_FLAGS := -block -inline -specialize -d0 -no-trace -explicit-use -nursery 256k -I src \
	-C -Isrc -C -fPIE -C -UC_ENABLE_PTABLES \
	-C -DCOLLAR_VERSION=\"$(COLLAR_VERSION)\" \
	-C -DCOLLAR_DEFAULT_CURL=\"$(COLLAR_DEFAULT_CURL)\" \
	-C -DCOLLAR_DEFAULT_BASH=\"$(COLLAR_DEFAULT_BASH)\"

# csc adds a run path, which a static PIE cannot have. Use the C linker for that case.
CHICKEN_A := $(wildcard $(shell $(CSC) -ldflags 2>/dev/null | tr -d "'" | tr ' ' '\n' | sed -n 's/^-L//p' | head -n1)/libchicken.a)
STATIC_PIE := -static-pie -Wl,-z,pack-relative-relocs
LINK := $(CSC) $(if $(CHICKEN_A),-static)
ifneq ($(CHICKEN_A),)
ifeq ($(shell echo 'int main(void) { return 0; }' | $(CC) $(STATIC_PIE) -x c - -o /dev/null 2>/dev/null && echo yes),yes)
# No C++ exceptions or asynchronous stack unwinding in the generated C.
CSC_FLAGS += -C -fno-asynchronous-unwind-tables -C -fno-unwind-tables
LINK := $(CC) $(STATIC_PIE)
LDLIBS := $(CHICKEN_A) -lm
endif
endif

SRCS := \
	src/sys.scm \
	src/text.scm \
	src/voice.scm \
	src/config.scm \
	src/auth.scm \
	src/prices.scm \
	src/spinners.scm \
	src/render.scm \
	src/providers.scm \
	src/gemini.scm \
	src/jobs.scm \
	src/usage.scm \
	src/changes.scm \
	src/images.scm \
	src/secret.scm \
	src/agent.scm \
	src/goal.scm \
	src/vt.scm \
	src/drawings.scm \
	src/transcript.scm \
	src/editor.scm \
	src/vim.scm \
	src/completion.scm \
	src/panels.scm \
	src/find.scm \
	src/settings.scm \
	src/commands.scm \
	src/tui.scm \
	src/rpc.scm \
	src/main.scm

PREFIX ?= /usr/local

.PHONY: all build test smoke bench install clean

all: build

# Everything that is built goes to $(BUILD_DIR); nothing is written beside the sources.
build: $(BUILD_DIR)/collar $(BUILD_DIR)/collar-ws

$(BUILD_DIR)/collar-ws: src/ws.c
	@mkdir -p $(BUILD_DIR)
	$(CC) $(CPPFLAGS) $(CFLAGS) $< $(LDFLAGS) -lcurl -o $@

$(BUILD_DIR)/collar: $(SRCS) Makefile VERSION src/bytes.h src/spinners_data.h src/syntax.h src/voice.h
	@mkdir -p $(BUILD_DIR)
	$(CSC) $(CSC_FLAGS) -c src/main.scm -o $@.o
	$(LINK) $@.o $(LDLIBS) -o $@

# Only the main executable needs the static libc from the Nix shell.
test smoke bench $(BUILD_DIR)/collar-ws: private export NIX_LDFLAGS := $(filter-out %-static/lib,$(NIX_LDFLAGS))
test: $(BUILD_DIR)/collar
	$(CSC) -O2 -I src -C -Isrc tests/mock-server.scm -o $(BUILD_DIR)/mock-server
	$(CSC) -block -d0 -I src -C -Isrc -C -DCOLLAR_VERSION=\"$(COLLAR_VERSION)\" tests/run-tests.scm -o $(BUILD_DIR)/run-tests
	$(BUILD_DIR)/run-tests

smoke: $(BUILD_DIR)/collar
	bash tests/tui-smoke.sh $(BUILD_DIR)/collar

bench: $(BUILD_DIR)/collar
	bash tests/startup-bench.sh $(BUILD_DIR)/collar

install: build
	install -d $(DESTDIR)$(PREFIX)/bin $(DESTDIR)$(PREFIX)/share/man/man1
	install -m 0755 $(BUILD_DIR)/collar $(DESTDIR)$(PREFIX)/bin/collar
	install -m 0755 $(BUILD_DIR)/collar-ws $(DESTDIR)$(PREFIX)/bin/collar-ws
	install -m 0644 man/collar.1 $(DESTDIR)$(PREFIX)/share/man/man1/collar.1

clean:
	rm -rf $(BUILD_DIR) *.import.scm
