OCB_FLAGS = -use-ocamlfind -use-menhir -I src
OCB = ocamlbuild $(OCB_FLAGS)

LIB_FILES = dep2pict.cma dep2pict.cmxa dep2pict.a dep2pict.cmi dep2pict.cmx dep2pict.cmxs
INSTALL_FILES = $(LIB_FILES:%=_build/src/%)

VERSION = `cat VERSION`

build:
	$(OCB) $(LIB_FILES)

install: build uninstall
	ocamlfind install -patch-version $(VERSION) dep2pict META $(INSTALL_FILES)

uninstall:
	ocamlfind remove dep2pict

doc:
	$(OCB) dep2pict.docdir/index.html

.PHONY: all clean build

clean:
	$(OCB) -clean
