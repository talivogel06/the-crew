(lang dune 3.19)

(name the_crew)

(generate_opam_files)

(package
 (name the_crew)
 (synopsis "The Crew, playable online with two friends")
 (allow_empty)
 (depends
  (ocaml
   (>= 5.3))
  js_of_ocaml-compiler
  vdom
  yojson
  ppx_deriving
  ppx_deriving_yojson
  (alcotest :with-test)
  (ppx_expect :with-test)))
