(* invertedindex.sml

   Implementation of `INVERTED_INDEX` as a pure, opaque `InvertedIndex`
   structure.

   The whole thing is Basis-library `int`/`string` values threaded through pure
   helpers, so results are deterministic and identical under MLton and Poly/ML.
   There is no FFI, no wall-clock, no randomness, and no mutable state.

   Representation
   --------------
   We keep two things, both ordered for determinism:

     - `universe`: the strictly-ascending list of every doc id ever added. This
       is what `Not` complements against.

     - `terms`: an association list mapping each term to its postings. The
       postings for a term are an ascending-by-doc-id list of
       `(docid, positions)` pairs, where `positions` is the ascending list of
       0-based offsets at which the term occurs in that document.

   Both `universe` and the per-term posting lists are maintained sorted with no
   duplicates, so query answers come out in ascending order for free. Lookups
   are linear in the vocabulary; for the modest corpora this library targets
   that is plenty, and it keeps the code dependency-free and obviously pure. *)

structure InvertedIndex :> INVERTED_INDEX =
struct
  datatype expr =
      Term of string
    | And of expr * expr
    | Or of expr * expr
    | Not of expr
    | Phrase of string list

  (* postings for one term: (docid, ascending positions), ascending by docid. *)
  type termPostings = (int * int list) list

  type t =
    { universe : int list                 (* ascending, distinct doc ids   *)
    , terms    : (string * termPostings) list }  (* term -> its postings   *)

  val empty : t = { universe = [], terms = [] }

  (* ---- ordered-int-list set helpers (all ascending, duplicate-free) ---- *)

  fun insertInt (x, []) = [x]
    | insertInt (x, y :: ys) =
        if x < y then x :: y :: ys
        else if x = y then y :: ys
        else y :: insertInt (x, ys)

  fun union ([], ys) = ys
    | union (xs, []) = xs
    | union (x :: xs, y :: ys) =
        if x < y then x :: union (xs, y :: ys)
        else if x > y then y :: union (x :: xs, ys)
        else x :: union (xs, ys)

  fun intersect ([], _) = []
    | intersect (_, []) = []
    | intersect (x :: xs, y :: ys) =
        if x < y then intersect (xs, y :: ys)
        else if x > y then intersect (x :: xs, ys)
        else x :: intersect (xs, ys)

  (* `difference (xs, ys)` = elements of xs not in ys (both ascending). *)
  fun difference ([], _) = []
    | difference (xs, []) = xs
    | difference (x :: xs, y :: ys) =
        if x < y then x :: difference (xs, y :: ys)
        else if x > y then difference (x :: xs, ys)
        else difference (xs, ys)

  (* ---- association-list helpers over the term table ---- *)

  fun lookupTerm (terms : (string * termPostings) list, key) =
    case List.find (fn (k, _) => k = key) terms of
      SOME (_, ps) => ps
    | NONE => []

  (* Replace (or insert) the postings for `key`. *)
  fun setTerm (terms, key, ps) =
    let
      val without = List.filter (fn (k, _) => k <> key) terms
    in
      (key, ps) :: without
    end

  (* Remove every record of `docid` from a single term's postings. *)
  fun dropDoc (ps : termPostings, docid) =
    List.filter (fn (d, _) => d <> docid) ps

  (* Insert (docid, positions) into a term's postings, keeping it ascending by
     docid with no duplicate docid (caller guarantees docid is fresh here). *)
  fun addPosting (ps : termPostings, docid, positions) =
    let
      fun go [] = [(docid, positions)]
        | go ((d, p) :: rest) =
            if docid < d then (docid, positions) :: (d, p) :: rest
            else (d, p) :: go rest
    in
      go ps
    end

  (* ---- addDoc ---- *)

  (* Wipe any previous occurrence of `docid` from every term so that re-adding
     a document is last-write-wins. *)
  fun purgeDoc (terms, docid) =
    List.foldr
      (fn ((k, ps), acc) =>
         case dropDoc (ps, docid) of
           [] => acc                       (* term no longer occurs anywhere *)
         | ps' => (k, ps') :: acc)
      []
      terms

  (* Group a token list into (token -> ascending positions) for one document,
     scanning left to right so positions are naturally ascending. The
     accumulator is a `(string * int list) list`, distinct from the index's
     `termPostings`, so it gets its own tiny lookup/append helpers. *)
  fun tokenPositions tokens =
    let
      fun appendPos (acc : (string * int list) list, tok, i) =
        let
          val cur =
            case List.find (fn (k, _) => k = tok) acc of
              SOME (_, ps) => ps
            | NONE => []
          val without = List.filter (fn (k, _) => k <> tok) acc
        in
          (tok, cur @ [i]) :: without
        end
      fun go (_, [], acc) = acc
        | go (i, tok :: rest, acc) = go (i + 1, rest, appendPos (acc, tok, i))
    in
      go (0, tokens, [])
    end

  fun addDoc (idx : t) docid tokens : t =
    let
      val { universe, terms } = idx
      val cleaned = purgeDoc (terms, docid)
      val perTok = tokenPositions tokens
      val terms' =
        List.foldl
          (fn ((tok, positions), tbl) =>
             setTerm (tbl, tok, addPosting (lookupTerm (tbl, tok), docid, positions)))
          cleaned
          perTok
    in
      { universe = insertInt (docid, universe), terms = terms' }
    end

  (* ---- postings ---- *)

  fun postings (idx : t) term =
    if term = "" then []
    else List.map (fn (d, _) => d) (lookupTerm (#terms idx, term))

  (* ---- phrase matching via positions ---- *)

  (* docs in which `term` occurs, with that term's positions, ascending. *)
  fun postingsWithPos (idx : t) term : termPostings =
    if term = "" then [] else lookupTerm (#terms idx, term)

  (* For a doc that contains all phrase tokens, decide whether some occurrence
     of the run is contiguous and in order. `posLists` is the list of position
     lists for the phrase tokens, in phrase order. A phrase of tokens
     t0,t1,...,tk matches iff there is a base offset b with b ∈ positions(t0),
     b+1 ∈ positions(t1), ..., b+k ∈ positions(tk). *)
  fun member (x, xs) = List.exists (fn y => y = x) xs

  fun phraseHitsInDoc posLists =
    case posLists of
      [] => true
    | first :: rest =>
        List.exists
          (fn base =>
             let
               fun ok (_, []) = true
                 | ok (off, pl :: more) =
                     member (off, pl) andalso ok (off + 1, more)
             in
               ok (base + 1, rest)
             end)
          first

  (* docids (ascending) matching the phrase `ts`. *)
  fun phraseDocs (idx : t) ts =
    case ts of
      [] => #universe idx               (* empty phrase matches everything *)
    | [single] => postings idx single   (* degenerate to a plain term      *)
    | _ =>
        if List.exists (fn t => t = "") ts then []
        else
          let
            (* Candidate docs are those containing the first token; for each we
               look up every token's positions in that doc. *)
            val firstPostings = postingsWithPos idx (List.hd ts)
            fun positionsInDoc (term, docid) =
              case List.find (fn (d, _) => d = docid)
                     (postingsWithPos idx term) of
                SOME (_, ps) => ps
              | NONE => []
            fun docMatches docid =
              let
                (* If any token is absent from the doc, its list is [] and the
                   conjunction fails inside phraseHitsInDoc. *)
                val posLists = List.map (fn t => positionsInDoc (t, docid)) ts
              in
                not (List.exists List.null posLists)
                andalso phraseHitsInDoc posLists
              end
          in
            List.filter docMatches (List.map (fn (d, _) => d) firstPostings)
          end

  (* ---- query evaluation ---- *)

  fun query (idx : t) e =
    case e of
      Term s => postings idx s
    | And (a, b) => intersect (query idx a, query idx b)
    | Or (a, b) => union (query idx a, query idx b)
    | Not a => difference (#universe idx, query idx a)
    | Phrase ts => phraseDocs idx ts
end
