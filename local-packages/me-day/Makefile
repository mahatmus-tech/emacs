EMACS    ?= emacs
PKG      := me-day
# me-day-draw.el is the pure drawing; it loads without Org or a panel.
FILES    := me-day-draw.el me-day.el me-day-decide.el
TESTS    := me-day-draw-tests.el me-day-tests.el me-day-decide-tests.el
# The panel reads what the dashboard, the daily and the cockpit read, and
# shares its tabs, keys and header line through me-panel.
DEPS     := -L . -L ../me-dashboard -L ../me-meeting -L ../me-task -L ../me-spec -L ../me-panel
# Extra -L flags for dependencies that are not on the default load path,
# e.g. LOADPATH="-L ~/.emacs.d/straight/build/magit-section".
LOADPATH ?=

.PHONY: test compile checkdoc clean shot

# NAME:WIDTH:HEIGHT of the SVG and the PNG made from it, the sizes of the
# pictures the panel was designed against.  Needs rsvg-convert.
SHOTS    := tv:3840:2064:1920:1032 ultrawide:2560:1010:1280:505 half:1280:1380:896:966
SHOTDIR  := ../../var/me-day

shot:
	@mkdir -p $(SHOTDIR)
	@set -e; for s in $(SHOTS); do \
	  IFS=:; set -- $$s; unset IFS; \
	  $(EMACS) -Q --batch -L . -L ../me-panel -l me-day-draw -l me-day-sample --eval "(with-temp-file \"$(SHOTDIR)/$$1.svg\" (svg-print (car (me/day-draw me/day-sample $$2 $$3 (me/day-colors)))))"; \
	  rsvg-convert -w $$4 -h $$5 -o $(SHOTDIR)/$$1.png $(SHOTDIR)/$$1.svg; \
	done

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
