(lang dune 3.5)

(name dep2pictlib)

(version 2.38.1)

(using menhir 2.0)

(generate_opam_files true)

(source
 (uri https://gitlab.inria.fr/dep2pict/libcaml_dep2pict))

(authors "Bruno Guillaume")

(maintainers "Bruno.Guillaume@inria.fr")

(package
 (name dep2pictlib)
 (synopsis "Drawing dependency tree")
 (description "Drawing dependency tree")
 (depends
  (ocaml
   (>= "4.13.0"))
  dune
  menhir
  (containers
   (>= "3.6"))
  yojson
  ANSITerminal
  (camomile
   (< "2.0"))
  cairo2)
 (tags (nlp))
 (conflicts libcaml-dep2pict))
