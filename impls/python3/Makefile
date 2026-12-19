pl += missing-module-docstring
pl += missing-class-docstring
pl += missing-function-docstring
ifdef onlystepa
  sources = $(filter-out step%.py,$(wildcard *.py)) stepA_mal.py
else
  sources = *.py
  pl += R0801 # Similar lines in 2 files (steps...)
endif

all:

check:
	pylint --disable=$(shell echo $(pl) | sed 's/ /,/g') $(sources)
	mypy $(sources)
	black $(sources)
	python3 -m doctest $(sources)

clean:
	rm -f *~
	rm -fr __pycache__/ .mypy_cache/
