SBCL         ?= sbcl
CC           ?= cc
CFLAGS       ?= -std=c11 -O2 -Wall -Wextra -Werror -D_GNU_SOURCE
SBCL_HEAP_MB ?= 64
BUILD_DIR    := build
IMAGE        := $(BUILD_DIR)/cl-init
SPAWN_BIN    := $(BUILD_DIR)/lilac-spawn
SWITCH_BIN   := $(BUILD_DIR)/lilac-switch-root

.PHONY: all test test-spawn test-switch-root build-spawn build-switch-root build-image clean

all: build-spawn build-switch-root build-image

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

build-spawn: | $(BUILD_DIR)
	$(CC) $(CFLAGS) c/lilac_spawn.c -o "$(SPAWN_BIN).tmp"
	mv -f "$(SPAWN_BIN).tmp" "$(SPAWN_BIN)"

build-switch-root: | $(BUILD_DIR)
	$(CC) $(CFLAGS) c/lilac_switch_root.c -o "$(SWITCH_BIN).tmp"
	mv -f "$(SWITCH_BIN).tmp" "$(SWITCH_BIN)"

test-spawn:
	./tests/test-spawn.sh

test-switch-root: build-switch-root
	./tests/test-switch-root.sh

test: build-spawn build-switch-root
	$(SBCL) --noinform --non-interactive --load tests/run-tests.lisp

# Low-RAM friendly standalone executable core (compressed via zstd when supported).
# Auto-detects PID 1 at runtime; also supports --serve and --ctl when run unprivileged.
# Pre-compile FASLs with default heap so cold-cache builds never exhaust the 64 MiB runtime heap.
build-image: | $(BUILD_DIR)
	$(SBCL) --noinform --non-interactive \
		--eval '(require :asdf)' \
		--eval '(require :sb-posix)' \
		--eval '(require :sb-bsd-sockets)' \
		--eval '(asdf:load-asd (merge-pathnames "cl-init.asd" (truename ".")))' \
		--eval '(asdf:compile-system "cl-init")'
	$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) --noinform --non-interactive \
		--eval '(require :asdf)' \
		--eval '(require :sb-posix)' \
		--eval '(require :sb-bsd-sockets)' \
		--eval '(asdf:load-asd (merge-pathnames "cl-init.asd" (truename ".")))' \
		--eval '(asdf:load-system "cl-init")' \
		--eval '(sb-ext:save-lisp-and-die "$(IMAGE).tmp" :toplevel (function cl-init:cl-init-cli-main) :executable t :save-runtime-options t :compression (if (member :sb-core-compression *features*) t nil))'
	mv -f "$(IMAGE).tmp" "$(IMAGE)"

clean:
	rm -rf $(BUILD_DIR)
