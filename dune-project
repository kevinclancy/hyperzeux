(lang dune 3.13)

(name hyperzeux)

(generate_opam_files true)

(source
 (github kevinclancy/hyperzeux))

(authors "Kevin Clancy")

(maintainers "Kevin Clancy")

(package
 (name hyperzeux)
 (synopsis "A MegaZeux-inspired game creation system")
 (description
  "A library for making grid-based games out of concurrently acting agents, along with an in-game level editor.")
 (depends
  (ocaml (>= 5.2))
  (raylib (>= 1.4.0))
  (raygui (>= 1.4.0))
  (alcotest :with-test)))
