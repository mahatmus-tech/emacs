EMACS    ?= emacs
PKG      := me-spec
# The package has two files: the lookup and the cockpit (me-spec-cockpit.el).
FILES    := me-spec.el me-spec-cockpit.el
TESTS    := me-spec-tests.el me-spec-cockpit-tests.el
# Extra -L flags for dependencies that are not on the default load path,
# e.g. LOADPATH="-L ~/.emacs.d/straight/build/magit-section".
LOADPATH ?=

.PHONY: test compile checkdoc clean

test:
	$(EMACS) -Q --batch -L . $(LOADPATH) -l ert $(foreach t,$(TESTS),-l $(t)) -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . $(LOADPATH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(FILES)
	rm -f *.elc

checkdoc:
	@for f in $(FILES); do \
	  out=$$($(EMACS) -Q --batch --eval "(checkdoc-file \"$$f\")" 2>&1); \
	  echo "$$out"; \
	  if echo "$$out" | grep -q "^$$f:[0-9]"; then exit 1; fi; \
	done

clean:
	rm -f *.elc
