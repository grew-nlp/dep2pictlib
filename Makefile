OCB_FLAGS = -use-ocamlfind -use-menhir -I src
OCB = ocamlbuild $(OCB_FLAGS)

LIB_FILES = dep2pict.cma dep2pict.cmxa dep2pict.a dep2pict.cmi dep2pict.cmx
INSTALL_FILES = $(LIB_FILES:%=_build/src/%)

VERSION = `cat VERSION`

build: sanity
	$(OCB) $(LIB_FILES)

install: build uninstall
	ocamlfind install -patch-version $(VERSION) dep2pict META $(INSTALL_FILES)

uninstall:
	ocamlfind remove dep2pict

doc:
	$(OCB) dep2pict.docdir/index.html

sanity:
	# check that packages can be found
	ocamlfind query camomile
	ocamlfind query cairo2
	ocamlfind query log 

.PHONY: all clean build sanity

clean:
	$(OCB) -clean
