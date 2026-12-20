# collar — Minimal single-shell Scheme TUI agent harness
# Built with CHICKEN Scheme 5 -> native ELF binary.

CSC ?= csc
CC  ?= cc
BUILD_DIR ?= build

# Compile-time default paths for curl and bash (overridden by Nix).
COLLAR_DEFAULT_CURL ?= curl
COLLAR_DEFAULT_BASH ?= bash

CSC_FLAGS := -O3 -d0 -no-trace -explicit-use -heap-size 4M -nursery 1M -I src \
	-C -Isrc \
	-C -DCOLLAR_DEFAULT_CURL=\"$(COLLAR_DEFAULT_CURL)\" \
	-C -DCOLLAR_DEFAULT_BASH=\"$(COLLAR_DEFAULT_BASH)\"

# Link libchicken statically when libchicken.a is available for fastest cold start.
STATIC_FLAG := $(shell \
	libdir=$$($(CSC) -ldflags 2>/dev/null | tr -d "'" | tr ' ' '\n' | sed -n 's/^-L//p' | head -n1); \
	if [ -n "$$libdir" ] && [ -f "$$libdir/libchicken.a" ]; then echo "-static"; fi)

SRCS := \
	src/sys.scm \
	src/text.scm \
	src/config.scm \
	src/auth.scm \
	src/spinners.scm \
	src/render.scm \
	src/providers.scm \
	src/jobs.scm \
	src/usage.scm \
	src/changes.scm \
	src/images.scm \
	src/secret.scm \
	src/agent.scm \
	src/goal.scm \
	src/vt.scm \
	src/transcript.scm \
	src/editor.scm \
	src/panels.scm \
	src/settings.scm \
	src/commands.scm \
	src/tui.scm \
	src/main.scm

PREFIX ?= /usr/local

.PHONY: all build test smoke bench install clean

all: build

# Everything that is built goes to $(BUILD_DIR); nothing is written beside the sources.
build: $(BUILD_DIR)/collar

$(BUILD_DIR)/collar: $(SRCS) src/spinners_data.h src/syntax.h
	@mkdir -p $(BUILD_DIR)
	$(CSC) $(CSC_FLAGS) $(STATIC_FLAG) src/main.scm -o $(BUILD_DIR)/collar

test: $(BUILD_DIR)/collar
	$(CSC) -O2 -I src -C -Isrc tests/mock-server.scm -o $(BUILD_DIR)/mock-server
	$(CSC) -O2 -I src -C -Isrc tests/run-tests.scm -o $(BUILD_DIR)/run-tests
	$(BUILD_DIR)/run-tests

smoke: $(BUILD_DIR)/collar
	bash tests/tui-smoke.sh $(BUILD_DIR)/collar

bench: $(BUILD_DIR)/collar
	bash tests/startup-bench.sh $(BUILD_DIR)/collar

install: $(BUILD_DIR)/collar
	install -d $(DESTDIR)$(PREFIX)/bin $(DESTDIR)$(PREFIX)/share/man/man1
	install -m 0755 $(BUILD_DIR)/collar $(DESTDIR)$(PREFIX)/bin/collar
	install -m 0644 man/collar.1 $(DESTDIR)$(PREFIX)/share/man/man1/collar.1

clean:
	rm -rf $(BUILD_DIR) *.import.scm
