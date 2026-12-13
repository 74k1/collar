# scsh — Minimal single-shell Scheme TUI agent harness
# Built with CHICKEN Scheme 5 -> native ELF binary.

CSC ?= csc
CC  ?= cc
BUILD_DIR ?= build

# Compile-time default paths for curl and bash (overridden by Nix).
SCSH_DEFAULT_CURL ?= curl
SCSH_DEFAULT_BASH ?= bash

CSC_FLAGS := -O3 -d0 -no-trace -I src \
	-C -Isrc \
	-C -DSCSH_DEFAULT_CURL=\"$(SCSH_DEFAULT_CURL)\" \
	-C -DSCSH_DEFAULT_BASH=\"$(SCSH_DEFAULT_BASH)\"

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
	src/kb.scm \
	src/plan.scm \
	src/rlm.scm \
	src/agent.scm \
	src/tui.scm \
	src/main.scm

.PHONY: all build test smoke bench clean

all: build

build: scsh

scsh: $(SRCS) src/spinners_data.h
	@mkdir -p $(BUILD_DIR)
	$(CSC) $(CSC_FLAGS) $(STATIC_FLAG) src/main.scm -o scsh

test: scsh
	@mkdir -p $(BUILD_DIR)
	$(CSC) -O2 -I src -C -Isrc tests/mock-server.scm -o $(BUILD_DIR)/mock-server
	$(CSC) -O2 -I src -C -Isrc tests/run-tests.scm -o $(BUILD_DIR)/run-tests
	$(BUILD_DIR)/run-tests

smoke: scsh
	bash tests/tui-smoke.sh ./scsh

bench: scsh
	bash tests/startup-bench.sh ./scsh

clean:
	rm -rf scsh scsh-core $(BUILD_DIR) *.import.scm
