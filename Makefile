EMACS ?= emacs
# Dependencies are sibling directories of the main checkout.  In a linked
# git worktree that is the checkout the worktree belongs to, not the
# worktree's own parent.  Override with `make DEPS_DIR=/path/`.
GIT_COMMON_DIR := $(shell git rev-parse --path-format=absolute --git-common-dir 2>/dev/null)
CHECKOUT_DIR := $(if $(GIT_COMMON_DIR),$(patsubst %/,%,$(dir $(GIT_COMMON_DIR))),$(CURDIR))
DEPS_DIR ?= $(dir $(CHECKOUT_DIR))
LOAD_PATH := -L $(CURDIR) -L test \
             -L $(DEPS_DIR)plz \
             -L $(DEPS_DIR)dash \
             -L $(DEPS_DIR)s \
             -L $(DEPS_DIR)compat \
             -L $(DEPS_DIR)transient/lisp \
             -L $(DEPS_DIR)cond-let \
             -L $(DEPS_DIR)seq \
             -L $(DEPS_DIR)llama

TEST_FILES = \
  test/gdocs-test-helpers.el \
  test/gdocs-auth-test.el \
  test/gdocs-api-test.el \
  test/gdocs-convert-test.el \
  test/gdocs-diff-test.el \
  test/gdocs-sync-test.el \
  test/gdocs-merge-test.el \
  test/gdocs-roundtrip-test.el \
  test/gdocs-test.el

LOAD_TESTS = $(foreach f,$(TEST_FILES),-l $(f))

SRC_FILES := $(wildcard gdocs*.el)

.PHONY: test test-verbose compile clean

# plz.el's macros read `byte-compile-current-buffer' at expansion time,
# and a batch Emacs 31 does not load bytecomp before loading plz from source.
test:
	$(EMACS) -Q --batch $(LOAD_PATH) -l bytecomp -l ert $(LOAD_TESTS) \
	  -f ert-run-tests-batch-and-exit

test-verbose:
	$(EMACS) -Q --batch $(LOAD_PATH) -l bytecomp -l ert $(LOAD_TESTS) \
	  --eval '(ert-run-tests-batch-and-exit t)'

compile:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRC_FILES)

clean:
	rm -f *.elc test/*.elc
