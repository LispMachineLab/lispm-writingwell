EMACS ?= emacs
LISPM_SDK ?= ../lispm/sdk
LOAD_PATH = -L . -L $(LISPM_SDK) -L test
SRCS = lispm-writingwell-model.el \
       lispm-writingwell-ai.el \
       lispm-writingwell-render.el \
       lispm-writingwell-ui.el \
       lispm-writingwell.el

.PHONY: test compile checkdoc check bench

bench:
	$(EMACS) -Q --batch $(LOAD_PATH) -l bench/run-bench.el -f lispm-writingwell-bench-main

test:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  -l test/lispm-writingwell-test.el \
	  -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRCS); \
	status=$$?; rm -f *.elc; exit $$status

checkdoc:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval '(require (quote checkdoc))' \
	  --eval '(dolist (f command-line-args-left) (checkdoc-file f))' \
	  $(SRCS)

check: compile test
