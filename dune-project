(lang dune 3.0)

(name monkey)

(generate_opam_files true)

(source
 (github shivangraval50/monkey-ocaml))

(authors "Your Name")

(maintainers "Your Name")

(license MIT)

(package
 (allow_empty)
 (name monkey)
 (synopsis "A tree-walking interpreter and bytecode VM for the Monkey language, in OCaml")
 (description
  "An implementation of the Monkey programming language featuring a hand-written lexer and Pratt parser, a tree-walking evaluator with closures, Hindley-Milner type inference (Algorithm W), a bytecode compiler with a stack-based virtual machine, and a mark-sweep garbage collector.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  (alcotest :with-test)
  (qcheck :with-test)
  (qcheck-alcotest :with-test)
  (ppx_expect :with-test)))
