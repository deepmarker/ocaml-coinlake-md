(lang dune 3.10)

(name coinlake_md)

(generate_opam_files true)

(source
 (github deepmarker/ocaml-coinlake-md))

(authors "Vincent Bernardoff <vbmithr@gmail.com>")

(maintainers "Vincent Bernardoff <vbmithr@gmail.com>")

(license ISC)

(package
 (name coinlake_md)
 (synopsis "Coinlake's live market data messages")
 (description
  "The SBE messages Coinlake's feed handlers publish: trades, quotes, books, orders and statistics. The schema, the codec generated from it, a writer that allocates nothing and a reader.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  core
  core_kernel
  core_unix
  bigdecimal
  ppx_jane
  sbe
  (splittable_random :with-test)
  (alcotest :with-test)))
