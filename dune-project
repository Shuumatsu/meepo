(lang dune 3.20)

(name meepo)

(version 0.1.0)

(implicit_transitive_deps false)

(generate_opam_files true)

(package
 (name meepo)
 (synopsis
  "A per-core, shared-nothing key-value server speaking the Redis protocol")
 (depends
  (ocaml
   (>= 5.4))
  cmdliner
  cstruct
  eio
  eio_main
  fmt
  logs
  mtime
  (alcotest :with-test)
  (qcheck-alcotest :with-test)
  (qcheck-core (and (>= 0.90) :with-test))))
