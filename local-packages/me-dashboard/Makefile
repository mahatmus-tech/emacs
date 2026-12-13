EMACS    ?= emacs
PKG      := me-dashboard
# The package has two files: the dashboard and the task board (me-board.el).
FILES    := me-dashboard.el me-board.el
TESTS    := me-dashboard-tests.el me-board-tests.el
# The board reads the agenda files with me-meeting, which requires me-task;
# every panel shares its tabs, keys and header line through me-panel.
DEPS     := -L . -L ../me-meeting -L ../me-task -L ../me-panel
# Extra -L flags for dependencies that are not on the default load path,
# e.g. LOADPATH="-L ~/.emacs.d/straight/build/magit-section".
LOADPATH ?=

.PHONY: test compile checkdoc clean

test:
	$(EMACS) -Q --batch $(DEPS) $(LOADPATH) -l ert $(foreach t,$(TESTS),-l $(t)) -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch $(DEPS) $(LOADPATH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(FILES)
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
