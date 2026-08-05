(lang dune 3.17)

(generate_opam_files true)

(package
 (name babel-bench)
 (depends
  (ocaml
   (>= 5.2.0))
  dune
  ocaml-lsp-server
  ocamlformat
  ppxlib
  core
  yojson
  ppx_jane
  (expect_test_helpers_core :with-test)))
