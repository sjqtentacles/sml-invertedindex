(* test_properties.sml -- property-based checks (sml-check, seed 0wx1) of
   the INVERTED_INDEX API against a naive (docid -> tokens) association-list
   reference, over randomly generated corpora rather than just the fixed
   corpus the other suites use. *)

structure PropertyTests =
struct
  structure I = InvertedIndex

  val seed : Check.seed = 0wx1

  (* A small alphabet so terms actually recur across documents; doc ids are
     kept in a small range (0..9) so overwrite (last-add-wins) collisions
     show up often, and so the naive reference can enumerate "all ids that
     might have been added" by simply scanning 0..9. *)
  val alphabet = ["a", "b", "c", "d", "e"]
  val genTokens = Check.listOf (Check.elements alphabet)
  val genDoc = Check.tuple2 (Check.choose (0, 9), genTokens)
  val genDocs = Check.listOf genDoc
  val genTerm = Check.elements (alphabet @ ["zzz", ""])

  fun showTokens toks = "[" ^ String.concatWith "," toks ^ "]"
  fun showDocs docs =
    "[" ^ String.concatWith ","
            (List.map (fn (id, toks) => "(" ^ Int.toString id ^ "," ^ showTokens toks ^ ")") docs)
    ^ "]"

  fun buildIndex docs = List.foldl (fn ((id, toks), idx) => I.addDoc idx id toks) I.empty docs

  (* Naive reference model: last-add-wins association list of (docid,
     tokens), independent of the library's own bookkeeping. *)
  fun upsert ((id, toks), al) = (id, toks) :: List.filter (fn (id2, _) => id2 <> id) al
  fun naiveDocs docs = List.foldl upsert [] docs
  fun naiveLookup docs id = List.find (fn (id2, _) => id2 = id) (naiveDocs docs)
  val allIds = List.tabulate (10, fn i => i)

  fun naiveHasTerm docs id term =
    case naiveLookup docs id of
        SOME (_, toks) => List.exists (fn t => t = term) toks
      | NONE => false

  fun naivePostings docs term = List.filter (fn id => naiveHasTerm docs id term) allIds

  (* The universe: ascending ids of every document currently present. *)
  fun naiveUniverse docs = List.filter (fn id => isSome (naiveLookup docs id)) allIds

  fun run () =
    let
      val () = Harness.section "properties: postings vs a naive reference"
      val () =
        Harness.check "prop: postings matches a naive (docid,tokens) reference"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple2 (genDocs, genTerm))
                     (fn (docs, term) => showDocs docs ^ " term=\"" ^ term ^ "\"")
                     (fn (docs, term) => I.postings (buildIndex docs) term = naivePostings docs term)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () = Harness.section "properties: boolean query algebra"

      val () =
        Harness.check "prop: query (Not e) is the universe minus query e"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple2 (genDocs, genTerm))
                     (fn (docs, term) => showDocs docs ^ " term=\"" ^ term ^ "\"")
                     (fn (docs, term) =>
                        let
                          val idx = buildIndex docs
                          val notResult = I.query idx (I.Not (I.Term term))
                          val expected =
                            List.filter
                              (fn id => not (List.exists (fn x => x = id) (naivePostings docs term)))
                              (naiveUniverse docs)
                        in
                          notResult = expected
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: query (And a b) is the naive intersection"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple3 (genDocs, genTerm, genTerm))
                     (fn (docs, t1, t2) => showDocs docs ^ " t1=\"" ^ t1 ^ "\" t2=\"" ^ t2 ^ "\"")
                     (fn (docs, t1, t2) =>
                        let
                          val idx = buildIndex docs
                          val got = I.query idx (I.And (I.Term t1, I.Term t2))
                          val p1 = naivePostings docs t1
                          val expected = List.filter (fn id => List.exists (fn x => x = id) p1) (naivePostings docs t2)
                        in
                          got = expected
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: query (Or a b) is the naive union"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple3 (genDocs, genTerm, genTerm))
                     (fn (docs, t1, t2) => showDocs docs ^ " t1=\"" ^ t1 ^ "\" t2=\"" ^ t2 ^ "\"")
                     (fn (docs, t1, t2) =>
                        let
                          val idx = buildIndex docs
                          val got = I.query idx (I.Or (I.Term t1, I.Term t2))
                          val p1 = naivePostings docs t1
                          val p2 = naivePostings docs t2
                          val expected = List.filter (fn id => List.exists (fn x => x = id) p1 orelse List.exists (fn x => x = id) p2) allIds
                        in
                          got = expected
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: query (Phrase []) matches every added document"
          (case Check.quickCheck
                  (Check.forAll genDocs showDocs
                     (fn docs =>
                        let val idx = buildIndex docs
                        in I.query idx (I.Phrase []) = naiveUniverse docs end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () = Harness.section "properties: addDoc overwrite semantics"
      val () =
        Harness.check "prop: re-adding a docid replaces its tokens (last write wins)"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple2 (Check.tuple2 (Check.choose (0, 9), genTokens), genTokens))
                     (fn ((id, toks1), toks2) =>
                        "id=" ^ Int.toString id ^ " first=" ^ showTokens toks1
                        ^ " second=" ^ showTokens toks2)
                     (fn ((id, toks1), toks2) =>
                        let
                          val idx = I.addDoc (I.addDoc I.empty id toks1) id toks2
                          val docs = [(id, toks1), (id, toks2)]
                        in
                          List.all (fn term => I.postings idx term = naivePostings docs term)
                                   (alphabet @ ["zzz"])
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)
    in
      ()
    end
end
