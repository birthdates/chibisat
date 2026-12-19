(lang dune 3.20)
(name chibisat)
(version 0.1.0)
(generate_opam_files true)

(source (github birthdates/chibisat))
(license MIT)
(authors "Takahisa Watanabe" "Chibisat Contributors")
(maintainers "birthdates")
(homepage "https://github.com/birthdates/chibisat")
(bug_reports "https://github.com/birthdates/chibisat/issues")

(package
 (name chibisat)
 (synopsis "Modern OCaml 5 CDCL SAT solver with VSIDS, restarts, trace visualizer, and interactive Studio UI")
 (description "Chibisat is a modernized, zero-dependency OCaml 5 fork of takahisa/chibisat. It fixes legacy solver bugs, adds VSIDS variable ordering, phase saving, Luby restarts, live CDCL tracing, DIMACS verification, reproducible benchmarks, local JSON history, and a built-in interactive HTTP Studio UI.")
 (depends
  (ocaml (>= 4.14))
  (dune (>= 3.10))))
