(lang dune 3.19)

(name wordle)

(generate_opam_files true)

(authors "Mark Elvers <mark.elvers@tunbury.org>")

(maintainers "Mark Elvers <mark.elvers@tunbury.org>")

(license MIT)

(source
 (github mtelvers/wordle))

(package
 (name wordle)
 (synopsis "A Wordle solver for the terminal")
 (description "Enter each guess and the colours the game gave it; wordle lists every word still possible, ranked by the information each guess would reveal.")
 (depends
  (ocaml (>= 5.0))
  notty-community
  cmdliner
  js_of_ocaml
  js_of_ocaml-compiler))
