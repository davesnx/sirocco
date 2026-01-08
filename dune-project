(lang dune 3.20)
(generate_opam_files true)
(implicit_transitive_deps false)

(version 0.1.0)

(name sirocco)
(maintainers "David Sancho <dsnxmoreno@gmail.com>")
(authors "David Sancho <dsnxmoreno@gmail.com>")
(license MIT)
(source
 (github davesnx/sirocco))

(package
 (name sirocco)
 (synopsis "A JavaScript runtime built with OxCaml and JavaScriptCore.")
 (description "Nothing here yet.")
 (depends
  (ocaml-variants (= 5.2.0+ox))
   base
   stdio
   threads
   dune-build-info
   httpun
   httpun-types
   angstrom
   faraday
   bigstringaf
   (ocamlformat :with-dev-setup)
   (ocaml-lsp-server :with-dev-setup)))

(package
 (name jsc)
 (synopsis "JavaScriptCore engine bindings for OCaml")
 (description "Nothing here yet.")
 (depends
  (ocaml-variants (= 5.2.0+ox))
   base
   (ocamlformat :with-dev-setup)
   (ocaml-lsp-server :with-dev-setup)))
