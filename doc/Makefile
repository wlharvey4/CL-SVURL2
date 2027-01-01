# CL-SVURL2 guide.  Edit cl-svurl2.org only; the rest is built from it.
#   make          build cl-svurl2.info
#   make install  link it into the folder where Emacs looks for Lisp manuals
#   make clean    remove the built files

EMACS       ?= $(firstword $(wildcard /Applications/Emacs.app/Contents/MacOS/Emacs) emacs)
MAKEINFO    ?= makeinfo
INSTALLINFO ?= install-info
INFODIR     ?= $(HOME)/.local/src/common-lisp/share/info

.PHONY: all install clean
all: cl-svurl2.info

cl-svurl2.texi: cl-svurl2.org
	$(EMACS) -Q --batch cl-svurl2.org \
	  --eval "(progn (require 'ox-texinfo) (setq org-export-with-smart-quotes nil) (org-texinfo-export-to-texinfo))"

cl-svurl2.info: cl-svurl2.texi
	$(MAKEINFO) --no-split -o $@ $<

install: cl-svurl2.info
	mkdir -p $(INFODIR)
	ln -sf $(CURDIR)/cl-svurl2.info $(INFODIR)/cl-svurl2.info
	$(INSTALLINFO) --info-dir=$(INFODIR) cl-svurl2.info

clean:
	rm -f cl-svurl2.info cl-svurl2.texi
