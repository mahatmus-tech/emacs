EMACS    ?= emacs
PKG      := me-panel
# The package has three files: the palette, which loads alone, the shared
# keys, and the actions on a task,
# which load Org and so are apart.
FILES    := me-panel-look.el me-panel.el me-panel-task.el
TESTS    := me-panel-look-tests.el me-panel-tests.el me-panel-task-tests.el
# Extra -L flags for dependencies that are not on the default load path,
# e.g. LOADPATH="-L ~/.emacs.d/straight/build/magit-section".
LOADPATH ?=

.PHONY: test compile checkdoc clean

test:
	$(EMACS) -Q --batch -L . $(LOADPATH) -l ert $(foreach t,$(TESTS),-l $(t)) -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . $(LOADPATH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(FILES)
	rm -f $(FILES:.el=.elc)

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
