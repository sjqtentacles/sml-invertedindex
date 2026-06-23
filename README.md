# sml-invertedindex

[![CI](https://github.com/sjqtentacles/sml-invertedindex/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-invertedindex/actions/workflows/ci.yml)

An inverted-index information-retrieval toolkit in pure Standard ML —
documents are added as ordered token lists, the index records for every term
the set of documents that contain it together with the token **positions**, and
boolean / positional query expressions (`Term` / `And` / `Or` / `Not` /
`Phrase`) are evaluated against it. No FFI, no external dependencies, and
**deterministic**, byte-identically under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Status

- 52 assertions, green on MLton and Poly/ML.
- Basis library only; no vendored dependencies, builds standalone.
- Pure and deterministic across compilers: no FFI, no wall-clock, no ambient
  randomness, no threads. The same `addDoc` sequence always yields the same
  index, and every query answer is byte-identical across runs and compilers.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-invertedindex
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-invertedindex/... (via smlpkg)
in
  ...
end
```

This brings `structure InvertedIndex` into scope.

## Quick start

```sml
val tok = String.tokens (fn c => c = #" ")

(* build an index by adding documents (docid, token list) *)
val idx =
  List.foldl (fn ((id, txt), ix) => InvertedIndex.addDoc ix id (tok txt))
    InvertedIndex.empty
    [ (1, "the cat sat on the mat")
    , (2, "the dog sat on the log")
    , (3, "cats and dogs")
    , (4, "the cat and the dog") ]

(* postings: sorted doc ids containing a term *)
val ps = InvertedIndex.postings idx "the"      (* [1, 2, 4] *)

(* boolean queries: And / Or / Not (Not is over the universe of added docs) *)
open InvertedIndex
val a = query idx (And (Term "cat", Term "dog"))   (* [4]     *)
val o = query idx (Or  (Term "cat", Term "dog"))   (* [1,2,4] *)
val n = query idx (Not (Term "the"))               (* [3]     *)

(* positional phrase queries: tokens must be adjacent and in order *)
val p1 = query idx (Phrase (tok "the cat"))        (* [1, 4]  *)
val p2 = query idx (Phrase (tok "cat the"))        (* []  (wrong order) *)
val p3 = query idx (Phrase (tok "sat on the"))     (* [1, 2]  *)
```

## API (`signature INVERTED_INDEX`)

```sml
(* the index (abstract) *)
type t

(* boolean / positional query expressions *)
datatype expr =
    Term of string
  | And of expr * expr
  | Or of expr * expr
  | Not of expr
  | Phrase of string list

val empty    : t
val addDoc   : t -> int -> string list -> t   (* docid, tokens; records positions *)
val postings : t -> string -> int list        (* sorted doc ids containing term    *)
val query    : t -> expr -> int list           (* sorted matching doc ids           *)
```

### Conventions

- **Document ids** are arbitrary `int`s supplied by the caller. Adding the
  same id twice **replaces** that document's previous tokens (last write
  wins), so the index is a function of the final token list per id.
- `postings` and `query` always return doc ids in **strictly ascending order**
  with no duplicates, regardless of insertion order.
- The **empty string** and unknown terms yield `[]` from `postings` and
  `Term`.
- `Not e` is the complement of `query e` within the **universe** of all doc
  ids added so far — never against any external corpus. Adding a document
  (even one with no tokens) enlarges that universe.
- `Phrase ts` matches a document iff its recorded positions contain `ts` as a
  **contiguous, in-order run**. The empty phrase matches every added document;
  a single-token phrase is equivalent to `Term`. A phrase containing an
  unknown or empty token matches nothing.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite (52 assertions) over a small
fixed corpus with hand-derived expected sets: postings ordering and
deduplication, last-write-wins re-adds, AND/OR/NOT set algebra (including De
Morgan cross-checks and `Not` relative to the added-document universe),
positional phrase matching (adjacency, direction, length, single/empty
phrases, and phrases composed inside boolean queries).

## Example

`make example` builds a five-document corpus and prints deterministic postings,
boolean, and phrase query results (byte-identical under MLton and Poly/ML):

```
=== sml-invertedindex demo ====================================

Corpus (docid: text)
  1: the quick brown fox jumps over the lazy dog
  2: the lazy dog sleeps in the sun
  3: a quick brown cat watches the fox
  4: the dog and the fox are friends
  5: brown bears love honey

Postings (sorted doc ids containing the term)
  the    -> [1, 2, 3, 4]
  brown  -> [1, 3, 5]
  fox    -> [1, 3, 4]
  dog    -> [1, 2, 4]
  quick  -> [1, 3]
  zebra  -> []   (unknown term)

Boolean queries
  brown AND fox        -> [1, 3]
  dog OR cat           -> [1, 2, 3, 4]
  NOT the              -> [5]
  fox AND NOT quick    -> [4]
  (quick OR lazy) AND dog -> [1, 2]

Phrase queries (tokens must be adjacent, in order)
  "brown fox"          -> [1]
  "quick brown"        -> [1, 3]
  "the lazy dog"       -> [1, 2]
  "fox brown"          -> []   (wrong order)
  "the fox" AND dog    -> [4]

===============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator can crash on some inputs. See
`.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).
