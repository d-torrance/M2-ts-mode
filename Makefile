EMACS ?= emacs
LOAD_PATH ?=
VERSION := $(shell sed -n 's/^;; Version: //p' M2-ts-mode.el)
REQUIRES := $(shell sed -n 's/^;; Package-Requires: //p' M2-ts-mode.el)
DESCRIPTION := $(shell sed -n '1s/^;;; M2-ts-mode\.el --- \(.*\) -\*- lexical-binding: t -\*-$$/\1/p' M2-ts-mode.el)
PACKAGE = M2-ts-mode-$(VERSION)
PACKAGE_FILES = M2-ts-mode.el README.md NEWS LICENSE

all: dist

dist: dist/$(PACKAGE).tar

dist/$(PACKAGE).tar: $(PACKAGE_FILES) Makefile
	mkdir -p dist/$(PACKAGE)
	cp $(PACKAGE_FILES) dist/$(PACKAGE)/
	printf '%s\n' '(define-package "M2-ts-mode" "$(VERSION)" "$(DESCRIPTION)" '\''$(REQUIRES))' > dist/$(PACKAGE)/M2-ts-mode-pkg.el
	tar -cf $@ -C dist $(addprefix $(PACKAGE)/,$(PACKAGE_FILES) M2-ts-mode-pkg.el)

check:
	$(EMACS) -Q --batch -f package-activate-all -L . $(LOAD_PATH) \
	  -l test/M2-ts-mode-tests.el -f ert-run-tests-batch-and-exit

clean:
	rm -rf dist

.PHONY: all dist check clean
