EMACS ?= emacs
LOAD_PATH = -L .

.PHONY: build
build:
	$(EMACS) $(LOAD_PATH) --batch --eval "(setq byte-compile-error-on-warn t)" \
		-f batch-byte-compile lazy.el

.PHONY: lint
lint:
	$(EMACS) $(LOAD_PATH) --batch \
		--eval "(require 'checkdoc)" \
		--eval "(advice-add 'checkdoc-error :before (lambda (&rest _) (setq checkdoc-failed t)))" \
		--eval '(progn (checkdoc-file "lazy.el") (when (bound-and-true-p checkdoc-failed) (kill-emacs 1)))'
	$(EMACS) $(LOAD_PATH) --batch \
		--eval "(require 'package-lint)" \
		-f package-lint-batch-and-exit lazy.el

.PHONY: compile
compile: lint build

.PHONY: test
test: build
	$(EMACS) $(LOAD_PATH) --batch -l ./lazy.el -l test/lazy-test.el \
		-f ert-run-tests-batch-and-exit
	$(EMACS) $(LOAD_PATH) --batch --eval "(setq byte-compile-error-on-warn t)" \
		-l ./lazy.elc -f batch-byte-compile test/lazy-test.el
	$(EMACS) $(LOAD_PATH) --batch -l ./lazy.elc -l test/lazy-test.elc \
		-f ert-run-tests-batch-and-exit

.PHONY: clean
clean:
	rm -f *.elc test/*.elc
