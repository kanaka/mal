SOURCES_BASE = mal_readline.py mal_types.py reader.py printer.py
SOURCES_LISP = env.py core.py stepA_mal.py
SOURCES = $(SOURCES_BASE) $(SOURCES_LISP)

pl += missing-module-docstring
pl += missing-class-docstring
pl += missing-function-docstring
ifdef onlystepa
  sources = $(SOURCES)
else
  sources = *.py
  pl += R0801 # Similar lines in 2 files (steps...)
endif

all:
	true

check:
	pylint --disable=$(shell echo $(pl) | sed 's/ /,/g') $(sources)
	black $(sources)

dist: mal.pyz mal

SHELL := bash
mal.pyz: $(SOURCES)
	cp stepA_mal.py __main__.py
	zip -q - __main__.py $+ > $@
	rm __main__.py

mal: mal.pyz
	echo '#!/usr/bin/env python' > $@
	cat $< >> $@
	chmod +x $@

clean:
	rm -f mal.pyz mal *.pyc
	rm -fr __pycache__/
