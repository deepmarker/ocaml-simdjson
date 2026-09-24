(lang dune 3.17)

(name simdjson)

(generate_opam_files true)

(source
 (github deepmarker/ocaml-simdjson))

(authors "Vincent Bernardoff <vb@luminar.eu.org>")

(maintainers "Vincent Bernardoff <vb@luminar.eu.org>")

(license ISC)

(package
 (name simdjson)
 (synopsis "OCaml bindings to simdjson's On-Demand API")
 (description
  "Read a few members of a JSON document and skip the rest, through simdjson's SIMD structural index. Cursors live in slots inside the parser, so reading allocates nothing but the strings extracted. Requires simdjson >= 4 as a system library.")
 (depends
  ocaml
  (alcotest :with-test))
 (tags
  (json simdjson parser)))
