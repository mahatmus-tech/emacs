EMACS    ?= emacs
PKG      := me-meeting
# Extra -L flags for dependencies that are not on the default load path,
# e.g. LOADPATH="-L ~/.emacs.d/straight/build/magit-section".
LOADPATH ?=

.PHONY: test compile checkdoc clean

# me-panel is optional at run time; the tests load it for the scope of the daily.
test:
	$(EMACS) -Q --batch -L . -L ../me-task -L ../me-panel $(LOADPATH) -l ert -l $(PKG)-tests.el -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -L ../me-task $(LOADPATH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(PKG).el
	rm -f $(PKG).elc

# The verb check is off, as it is by default from Emacs 31 on: it flags
# plain sentences ("the one Org uses"), and only on the older versions.
checkdoc:
	@out=$$($(EMACS) -Q --batch --eval '(progn (setq checkdoc-verb-check-experimental-flag nil) (checkdoc-file "$(PKG).el"))' 2>&1); \
	  echo "$$out"; \
	  if echo "$$out" | grep -q '^$(PKG).el:[0-9]'; then exit 1; fi

clean:
	rm -f *.elc
