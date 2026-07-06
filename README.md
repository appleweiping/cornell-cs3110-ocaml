# Cornell CS3110 — OCaml Programming: Correct + Efficient + Beautiful

> Functional programming in OCaml, from the basics to a language interpreter — an
> independent, from-scratch implementation of **CS3110 — OCaml Programming**
> (Cornell University), part of a [csdiy.wiki](https://csdiy.wiki/) full-catalog build.

![status](https://img.shields.io/badge/status-complete-brightgreen)
![language](https://img.shields.io/badge/OCaml-informational)
![build](https://img.shields.io/badge/dune-build%20passing-success)
![license](https://img.shields.io/badge/license-MIT-blue)

## Overview

CS3110 ("Data Structures and Functional Programming") is Cornell's flagship
functional-programming course, taught from the open textbook
[*OCaml Programming: Correct + Efficient + Beautiful*](https://cs3110.github.io/textbook/).
Per [csdiy.wiki](https://csdiy.wiki/编程入门/Functional/CS3110/), the course's work is
to complete **exercises selected from the textbook (1–4 star difficulty)** together
with the course's classic OCaml programming assignments (the *Adventure* game engine
and a *search engine*).

This repository implements, from scratch and in idiomatic OCaml:

- **Textbook exercise solutions** for every programming chapter — Basics, Data & Types,
  Higher-Order Programming, Modules, Mutability, Concurrency, Correctness, Data
  Structures, and Interpreters.
- **A2 "Adventure"** — a data-driven text-adventure *game engine* that loads worlds
  from JSON and drives them with a purely-functional `State`.
- **A3/A6 "Search"** — an inverted-index *search engine* answering boolean
  `AND … NOT …` / `OR … NOT …` queries, functorised over its dictionary backing.
- **A4-style interpreter** — a full lex → parse → typecheck → evaluate pipeline for
  **SimPL**, plus a **Core-OCaml** lambda-calculus evaluator with closures and `let rec`.

Everything is built with **dune** and verified by an **OUnit2** suite. To keep the
whole project buildable with only the standard library, the JSON reader used by the
adventure engine is hand-written rather than pulling in Yojson.

## Results (measured on WSL2 Ubuntu 24.04, OCaml 4.14.1, dune 3.24.0, `dune test`)

The full OUnit2 suite passes. See [`results/dune-test.txt`](results/dune-test.txt) for
the captured run, [`results/simpl.txt`](results/simpl.txt) for interpreter output, and
[`results/search.txt`](results/search.txt) for the search-engine demo.

| Component | What it does | Result (measured) |
|---|---|---|
| Ch. 2 Basics | expressions, recursion, `fib` | tests pass |
| Ch. 3 Data & Types | lists, variants, trees, `is_bst` | tests pass |
| Ch. 4 Higher-order | map/filter/fold, matrices | tests pass |
| Ch. 5 Modules | functors, `Map`/`Set`, fractions | tests pass |
| Ch. 6 Mutability | refs, arrays, in-place `normalize` | tests pass |
| Ch. 7 Concurrency | promises + Maybe/Writer monads | tests pass |
| Ch. 8 Correctness | equivalent queues, induction specs | tests pass |
| Ch. 9 Data Structures | hash tables, red-black tree, streams | tests pass |
| Ch. 10 Interpreters | SimPL + Core-OCaml lambda | tests pass |
| A2 Adventure | JSON world, command, functional state | tests pass |
| A3/A6 Search | inverted index, boolean queries | tests pass |

**Measured:** `dune test` → `Ran: 178 tests in: 1.95 seconds. OK` (OCaml 4.14.1, dune 3.24.0).
All 178 OUnit2 assertions across every chapter library and both assignments pass. The
interpreter, search engine, and adventure demos were run and their real output captured
(see [`results/simpl.txt`](results/simpl.txt), [`results/search.txt`](results/search.txt),
[`results/adventure.txt`](results/adventure.txt)).

## Implemented components

- [x] **Ch. 2 — Basics** (`lib/basics`) — `double`, `sign`, `rms`, `valid_date`, `fib` / `fib_fast`, named-argument `divide`.
- [x] **Ch. 3 — Data & Types** (`lib/data`) — list puzzles (`take`/`drop`, tail-recursive), `powerset`, `is_unimodal`, records & variants (student, pokemon, cards), trees (`depth`, `same_shape`, `is_bst`).
- [x] **Ch. 4 — Higher-Order Programming** (`lib/hop`) — `twice`/`repeat`, fold-based `product`/`exists`/`balance`, pipelines, curry/uncurry, full matrix algebra (`transpose`, `multiply_matrices`).
- [x] **Ch. 5 — Modular Programming** (`lib/modules`) — abstract `ReducedFraction`, a BST `Map`, a `Print` functor, `Map.Make`/`Set.Make` over custom orders.
- [x] **Ch. 6 — Mutability** (`lib/mut`) — refs, mutable records, `+=`, `norm`/`normalize` (both recursive and loop forms), `init_matrix`.
- [x] **Ch. 7 — Concurrency** (`lib/concurrency`) — a from-scratch **promise/resolver** library with `bind`/`map`/`join`/`both`, and the **Maybe** and **Writer** monads (monad laws checked).
- [x] **Ch. 8 — Correctness** (`lib/correctness`) — two provably-equivalent FIFO queues (simple vs. Okasaki batched, with an exposed rep invariant), and induction-flavoured spec properties (`rev` involutive, `map` fusion, merge-sort postcondition).
- [x] **Ch. 9 — Data Structures** (`lib/ds`) — separate-chaining hash table (functorised), linear-probing hash table with tombstones, persistent **red-black tree** with invariant checker, and lazy **streams** (Sieve of Eratosthenes, `e` approximation).
- [x] **Ch. 10 — Interpreters** (`lib/interp`) — the **SimPL** language: hand-written lexer, recursive-descent parser, static type checker, and both small-step (substitution) and big-step (environment) evaluators; plus **Core-OCaml** lambda calculus with closures, lexical scope, and `let rec`.
- [x] **A2 — Adventure** (`lib/adventure`, `bin/play.ml`) — `Adventure` (JSON world queries), `Command` (parse `go`/`quit`), `State` (purely-functional movement), an interactive driver, and sample worlds under `data/adventures/`.
- [x] **A3/A6 — Search** (`lib/search`, `bin/search_demo.ml`) — tokenizer, inverted index over a `Dictionary` functor argument, boolean query engine, with list- and tree-backed instances checked to agree.

## Project structure

```
cornell-cs3110-ocaml/
├── dune-project
├── bin/                  # runnable drivers
│   ├── simpl.ml          #   SimPL interpreter demo
│   ├── play.ml           #   A2 adventure game
│   └── search_demo.ml    #   A3 search engine demo
├── lib/
│   ├── basics/ data/ hop/ modules/ mut/   # textbook chapters 2–6
│   ├── concurrency/      # chapter 7: promises + monads
│   ├── correctness/      # chapter 8: queues + specs
│   ├── ds/               # chapter 9: hashtables, rbtree, streams
│   ├── interp/           # chapter 10: SimPL + lambda calculus
│   ├── adventure/        # A2: json, adventure, command, state
│   └── search/           # A3/A6: inverted-index engine
├── data/adventures/      # sample JSON worlds
├── test/                 # one OUnit2 suite covering everything
└── results/              # captured test + demo output
```

## How to run

Requires an OCaml switch with `dune` and `ounit2` (any OCaml 4.14+ or 5.x; verified on
4.14.1). On Linux/macOS/WSL:

```bash
opam switch create cs3110 ocaml-base-compiler.5.2.0   # or: opam switch create cs3110 ocaml-system
eval $(opam env --switch=cs3110)
opam install -y dune ounit2

# build everything
dune build

# run the full test suite
dune test

# play the adventure game
dune exec bin/play.exe data/adventures/ho_plaza.json

# run the interpreter and search demos
dune exec bin/simpl.exe
dune exec bin/search_demo.exe
```

## Verification

Verified on this machine (WSL2 Ubuntu 24.04, OCaml 4.14.1, dune 3.24.0) by running the
project's own OUnit2 suite with `dune test` — **178 tests, all passing, in ~2s**. Every
chapter library and both assignments are exercised; the interpreter is checked by
confirming its small-step and
big-step semantics agree, the search engine by confirming its list- and tree-backed
indices return identical results (differential testing), and the batched queue by
differential testing against the simple queue plus a representation-invariant check.
Captured output lives in [`results/`](results/).

## Tech stack

OCaml (verified on 4.14.1; builds on 4.14+/5.x), [dune](https://dune.build/) build
system, [OUnit2](https://opam.ocaml.org/packages/ounit2/) for testing. No third-party libraries beyond the test framework — the JSON reader,
lexer, and parser are all hand-written.

## Key ideas / what I learned

- **Algebraic data types + pattern matching** make tree/variant code (BSTs, red-black
  trees, ASTs) concise and total.
- **Functors** let one search engine or hash table run over any conforming data
  structure — abstraction with zero runtime cost.
- **Two operational semantics** (small-step substitution vs. big-step environment)
  for the same language, and a proof-by-testing that they agree.
- **Closures capture their defining environment**, giving lexical scope; `let rec`
  needs the function's own name bound in that environment.
- **Representation invariants** (Okasaki's batched queue, red-black balance) are the
  bridge between an efficient implementation and its simple specification.
- **Promises are just write-once boxes plus callback lists**; `bind` is the whole of
  cooperative asynchrony.

## Credits & license

Based on the assignments and textbook of **CS3110 — OCaml Programming: Correct +
Efficient + Beautiful** by Michael R. Clarkson et al., Cornell University. This
repository is an independent educational reimplementation; all course materials,
specifications, and the textbook belong to their original authors. Original code in
this repo is released under the [MIT License](LICENSE).
