# Chibisat

[![CI](https://github.com/birthdates/chibisat/actions/workflows/ci.yml/badge.svg)](https://github.com/birthdates/chibisat/actions/workflows/ci.yml)
![OCaml](https://img.shields.io/badge/OCaml-5.x-EC6813?logo=ocaml&logoColor=white)
![License](https://img.shields.io/badge/License-MIT-blue.svg)
![Dependencies](https://img.shields.io/badge/Dependencies-Zero-brightgreen.svg)

A heavily upgraded, modernized OCaml 5 fork of [`takahisa/chibisat`](https://github.com/takahisa/chibisat) — a Conflict-Driven Clause Learning (CDCL) SAT solver now featuring **VSIDS activity ordering**, **phase saving**, **Luby restarts**, **live CDCL trace inspection**, **DIMACS model verification**, **local persistence**, **reproducible benchmarks**, and a **built-in interactive HTTP Studio UI**.

---

## Why I built this

The original `chibisat` (2013) was a clean educational CDCL SAT solver written for OCaml 4.01 and `OMake`. On modern OCaml 5 toolchains it no longer compiled out of the box (legacy `Array.create`, `1do` typo in `vector.ml`, outdated `iteri`/`iter` interface signatures, `OMake` build), lacked modern heuristics (VSIDS, phase saving, restarts), and had subtle simplification/clause-learning bugs.

This fork brings `chibisat` into the modern OCaml 5 + Dune era with **zero external opam dependencies**, real bug fixes, a full CLI, an automated test suite, reproducible benchmarks, and a polished interactive web studio served directly by the OCaml binary.

---

## Features

| Feature | Upstream (2013) | This Fork |
|---|---|---|
| Build system | `OMakefile` (OCaml 4.01) | Modern `dune` 3.x (OCaml 5.x, zero opam deps) |
| Clause simplification | Buggy slice-index deduplication | Correct deduplication & tautology elimination |
| Learned clause watching | Could misplace asserting literal | Asserting literal pinned at index 0, highest level at 1 |
| Variable ordering | Linear sequential scan | **VSIDS** activity heuristic + decay + rescaling |
| Polarity selection | Always positive (`true`) | **Phase saving** |
| Restarts | None | **Luby restarts** (configurable) |
| DIMACS parser | Raw `Failure` exceptions | Pure-OCaml parser with line-numbered errors |
| Model verification | None | Built-in `--verify` clause checker |
| Interactive UI | None | Built-in HTTP **Chibisat Studio** (`chibisat serve`) |
| Preloaded demos | None | 8 classic SAT/UNSAT problems (PHP, N-Queens, Graph Coloring, 3-SAT, Horn) |
| Live CDCL trace | None | Decisions, propagations, conflicts, learned clauses, backjumps, restarts |
| Local persistence | None | Run history saved to `~/.chibisat/history.tsv` |
| Themes & UX | None | Midnight / Daylight / Terminal themes, undo/redo, `?` shortcuts modal |
| Benchmarks & CI | None | Reproducible `chibisat bench` + GitHub Actions workflow |

---

## Quick Start

Requires **OCaml >= 4.14** and **Dune >= 3.10** (no `opam` packages needed).

```bash
git clone https://github.com/birthdates/chibisat.git
cd chibisat

# Build & run tests
make build
make test

# List built-in demos
make demo

# Run reproducible benchmarks
make bench

# Launch interactive Studio UI at http://127.0.0.1:8080
make serve
```

### CLI Usage

```bash
dune exec chibisat -- solve --stats --verify formula.cnf
dune exec chibisat -- solve --heuristic seq --no-restarts formula.cnf
dune exec chibisat -- demo php32
dune exec chibisat -- bench
dune exec chibisat -- serve --port 8080
```

---

## Benchmarks

Measured with `dune exec chibisat -- bench` (OCaml 5.5.2, native/default Dune build, VSIDS + phase saving + Luby restarts):

| Benchmark  | Vars | Clauses | Result | Time (ms) | Decisions | Props | Conflicts | Learned |
|------------|-----:|--------:|--------|----------:|----------:|------:|----------:|--------:|
| PHP(3,2)   |    6 |       9 | UNSAT  |     0.014 |         1 |    10 |         2 |       1 |
| PHP(4,3)   |   12 |      22 | UNSAT  |     0.058 |         9 |    72 |         9 |       8 |
| PHP(5,4)   |   20 |      45 | UNSAT  |     0.321 |        46 |   353 |        35 |      34 |
| 4-Queens   |   16 |      80 | SAT    |     0.058 |         7 |    44 |         3 |       3 |
| 5-Queens   |   25 |     165 | SAT    |     0.060 |         2 |    23 |         0 |       0 |
| 6-Queens   |   36 |     296 | SAT    |     0.326 |        24 |   205 |        14 |      14 |
| K4 3-Col   |   12 |      34 | UNSAT  |     0.042 |         7 |    58 |         7 |       6 |
| C5 3-Col   |   15 |      35 | SAT    |     0.015 |         4 |    11 |         0 |       0 |

---

## License

This fork preserves the original **MIT License** from `takahisa/chibisat`. See [LICENSE.txt](LICENSE.txt).
