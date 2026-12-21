# make check sources=reader.py    may be convenient
sources ?= *.py

pl += missing-module-docstring
pl += missing-class-docstring
pl += missing-function-docstring
pl += R0801 # Similar lines in 2 files (steps...)

all:

check:
	pylint --disable=$(shell echo $(pl) | sed 's/ /,/g') $(sources)
	mypy $(sources)
	black $(sources)

clean:
	rm -f *~
	rm -fr __pycache__/ .mypy_cache/
