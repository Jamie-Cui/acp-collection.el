EMACS ?= emacs
ELPA_DIR ?= $(HOME)/.emacs.d/elpa
COVERAGE_DIR ?= coverage
SITE_DIR ?= _site
export ELPA_DIR COVERAGE_DIR SITE_DIR

.PHONY: test compile lint ci-deps coverage deps-check docs
test:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-test
compile:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-compile
lint:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-lint
ci-deps:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-install-ci-dependencies
coverage:
	$(EMACS) -Q --batch -l tools/check.el -l tools/coverage.el -f acp-collection-coverage-batch
deps-check:
	@$(EMACS) -Q --batch -l tools/check.el -f package-check-dependencies
docs:
	$(EMACS) -Q --batch -l tools/build-docs.el -f acp-collection-build-docs
