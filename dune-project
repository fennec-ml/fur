(lang dune 3.17)

(name fur)

(implicit_transitive_deps false)

(using menhir 2.1)

(dialect
 (name mlx)
 (implementation
  (extension mlx)
  (merlin_reader fur)
  (preprocess
   (run %{bin:fur} mlx %{input-file}))))

(generate_opam_files true)

(source
 (github fennec-ml/fur))

(license MIT "LGPL-2.1-only WITH OCaml-LGPL-linking-exception")

(authors "Anonyfox")

(maintainers "Anonyfox")

(package
 (name fur)
 (synopsis "Components for OCaml that render on the server and live on in the browser")
 (description
  "Write a component once, in OCaml with JSX: the server renders it to HTML in microseconds, and the browser takes over what is there. Fur has signals, a router, the head and the data of a page, islands for pages that are otherwise still, scoped styles, and typed markup, where a wrong attribute does not compile. It needs no JavaScript toolchain, and fits behind any web server.")
 (documentation https://ocaml.org/p/fur/latest/doc)
 (tags
  ("org:fennec-ml" ui components ssr hydration signals jsx router web js_of_ocaml))
 (depends
  (ocaml
   (>= 5.2))
  (eio
   (>= 1.2))
  (js_of_ocaml-compiler
   (>= 6.3.2))
  (menhir
   (and (>= 20210419) :build))
  (menhirLib
   (and (>= 20210419) :build))
  (ocaml-compiler-libs
   (>= v0.17.0))
  (ppxlib
   (>= 0.36.0))
  (eio_main
   (and
    (>= 1.2)
    :with-test))
  (hunt
   (and
    (>= 0.1.4)
    :with-test))))
