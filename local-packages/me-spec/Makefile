EMACS    ?= emacs
PKG      := me-spec
# The package has four files: the lookup, the cockpit, the Org links and the agent list.
FILES    := me-spec.el me-spec-cockpit.el me-spec-org.el me-spec-agents.el
TESTS    := me-spec-tests.el me-spec-cockpit-tests.el me-spec-org-tests.el me-spec-agents-tests.el
# Extra -L flags for dependencies that are not on the default load path,
# e.g. LOADPATH="-L ~/.emacs.d/straight/build/magit-section".
# The cockpit shares tabs, keys and the header line with the other panels (me-panel).
LOADPATH ?=

.PHONY: test compile checkdoc clean

test:
	$(EMACS) -Q --batch -L . -L ../me-panel $(LOADPATH) -l ert $(foreach t,$(TESTS),-l $(t)) -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -L ../me-panel $(LOADPATH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(FILES)
	rm -f *.elc

# The verb check is off, as it is by default from Emacs 31 on: it flags
# plain sentences ("the one Org uses"), and only on the older versions.
checkdoc:
	@for f in $(FILES); do \
	  out=$$($(EMACS) -Q --batch --eval "(progn (setq checkdoc-verb-check-experimental-flag nil) (checkdoc-file \"$$f\"))" 2>&1); \
	  echo "$$out"; \
	  if echo "$$out" | grep -q "^$$f:[0-9]"; then exit 1; fi; \
	done

clean:
	rm -f *.elc
