(* invertedindex.sig

   A small, pure inverted-index information-retrieval toolkit: documents are
   added as ordered token lists, the index records for every term the set of
   documents that contain it together with the token *positions*, and boolean
   query expressions (term / and / or / not / phrase) are evaluated against it.

   Everything is built on Basis-library `int`/`string` values threaded through
   pure helpers, so the structure is deterministic and behaves identically
   under MLton and Poly/ML. There is no FFI, no wall-clock, no ambient
   randomness, and no threads: the same sequence of `addDoc` calls always
   produces the same index, and every query answer is byte-identical across
   runs, machines, and compilers.

   Conventions:
     - Document ids are arbitrary `int`s supplied by the caller. Adding the
       same id twice replaces that document's previous postings (last write
       wins), so the index is a function of the final token list per id.
     - `postings` and `query` always return doc ids in strictly ascending
       order with no duplicates.
     - `Not e` is complemented against the *universe* of all doc ids that have
       been added so far, not against any external corpus.
     - `Phrase ts` matches a document iff its tokens contain the list `ts` as a
       contiguous, in-order run (using the recorded positions). The empty
       phrase matches every added document; a single-token phrase is
       equivalent to `Term`. *)

signature INVERTED_INDEX =
sig
  (* The inverted index. Abstract: build it with `empty` and `addDoc`. *)
  type t

  (* Boolean / positional query expressions. *)
  datatype expr =
      Term of string
    | And of expr * expr
    | Or of expr * expr
    | Not of expr
    | Phrase of string list

  (* The empty index: no documents, no terms. *)
  val empty : t

  (* `addDoc idx docid tokens` records `tokens` (in order) under `docid`,
     remembering each token's 0-based position. Re-adding an existing `docid`
     replaces its previous tokens. Returns the updated index. *)
  val addDoc : t -> int -> string list -> t

  (* `postings idx term` is the strictly-ascending list of doc ids whose token
     list contains `term`. The empty string and unknown terms yield `[]`. *)
  val postings : t -> string -> int list

  (* `query idx e` evaluates the boolean/positional expression `e` and returns
     the matching doc ids in strictly ascending order with no duplicates. *)
  val query : t -> expr -> int list
end
