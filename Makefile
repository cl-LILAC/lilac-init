SBCL      ?= sbcl
BUILD_DIR := build
IMAGE     := $(BUILD_DIR)/cl-init

.PHONY: test build-image clean

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

test:
	$(SBCL) --noinform --non-interactive --load tests/run-tests.lisp

build-image: | $(BUILD_DIR)
	$(SBCL) --noinform --non-interactive \
		--eval '(require :asdf)' \
		--eval '(require :sb-posix)' \
		--eval '(asdf:load-asd (merge-pathnames "cl-init.asd" (truename ".")))' \
		--eval '(asdf:load-system "cl-init")' \
		--eval '(sb-ext:save-lisp-and-die "$(IMAGE)" :toplevel (lambda () (cl-init:cl-init-main :dry-run t)) :executable t)'

clean:
	rm -rf $(BUILD_DIR)
