SBCL         ?= sbcl
SBCL_HEAP_MB ?= 64
BUILD_DIR    := build
IMAGE        := $(BUILD_DIR)/cl-init

.PHONY: test build-image clean

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

test:
	$(SBCL) --noinform --non-interactive --load tests/run-tests.lisp

# Low-RAM friendly standalone executable core (compressed via zstd when supported).
# Auto-detects PID 1 at runtime; also supports --serve and --ctl when run unprivileged.
build-image: | $(BUILD_DIR)
	$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) --noinform --non-interactive \
		--eval '(require :asdf)' \
		--eval '(require :sb-posix)' \
		--eval '(require :sb-bsd-sockets)' \
		--eval '(asdf:load-asd (merge-pathnames "cl-init.asd" (truename ".")))' \
		--eval '(asdf:load-system "cl-init")' \
		--eval '(sb-ext:save-lisp-and-die "$(IMAGE).tmp" :toplevel (function cl-init:cl-init-cli-main) :executable t :compression (if (member :sb-core-compression *features*) t nil))'
	mv -f "$(IMAGE).tmp" "$(IMAGE)"

clean:
	rm -rf $(BUILD_DIR)
