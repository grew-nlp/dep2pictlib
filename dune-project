(lang dune 3.5)

(name dep2pictlib)

(version 2.40.0)

(using menhir 2.0)

(generate_opam_files true)

(source
 (github grew-nlp/dep2pictlib))

(authors "Bruno Guillaume")

(maintainers "Bruno.Guillaume@inria.fr")

(license CECILL-2.1)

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
  cairo2)
 (tags (nlp))
 (conflicts libcaml-dep2pict))
