(lang dune 3.17)
(name cdd-ocaml)
(version 0.1.0)

(formatting
 (enabled_for dune))

(generate_opam_files true)

(authors "cdd-ocaml contributors")
(maintainers "cdd-ocaml contributors")
(license "Apache-2.0 OR MIT")
(homepage "https://github.com/SamuelMarks/cdd-ocaml")
(bug_reports "https://github.com/SamuelMarks/cdd-ocaml/issues")
(source
 (github SamuelMarks/cdd-ocaml))

(package
 (name cdd-ocaml)
 (synopsis "Trivia-preserving JSON and OCaml 5.5 UDT and codec SDK and CLI")
 (description
  "Zero-runtime-dependency OCaml 5.5 SDK and CLI for bidirectional conversion between JSON Schema / Sample JSON and OCaml records/classes, strongly-typed JSON codec generation, and lossless trivia-preserving in-place synchronization.")
 (depends
  (ocaml (>= 5.5.0))
  (dune (>= 3.17))
  (odoc :with-doc)
  (bisect_ppx_ng :with-test)))
