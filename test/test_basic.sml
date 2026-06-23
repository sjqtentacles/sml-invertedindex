(* test_basic.sml -- empty index, addDoc, postings, ordering, and the
   document-id universe.

   Fixed corpus (see Support):
     1: the cat sat on the mat
     2: the dog sat on the log
     3: cats and dogs
     4: the cat and the dog *)

structure BasicTests =
struct
  open Support
  structure I = InvertedIndex

  fun run () =
    let
      val () = Harness.section "empty index"
      val () = Harness.checkIntList "postings on empty = []"
                 ([], I.postings I.empty "anything")
      val () = Harness.checkIntList "query Term on empty = []"
                 ([], I.query I.empty (I.Term "x"))

      val () = Harness.section "postings"
      val () = Harness.checkIntList "the -> [1,2,4]"
                 ([1, 2, 4], I.postings corpus "the")
      val () = Harness.checkIntList "cat -> [1,4]"
                 ([1, 4], I.postings corpus "cat")
      val () = Harness.checkIntList "sat -> [1,2]"
                 ([1, 2], I.postings corpus "sat")
      val () = Harness.checkIntList "and -> [3,4]"
                 ([3, 4], I.postings corpus "and")
      (* "cats" (3) and "cat" (1,4) are distinct terms: no stemming. *)
      val () = Harness.checkIntList "cats -> [3]"
                 ([3], I.postings corpus "cats")

      val () = Harness.section "unknown and empty terms return []"
      val () = Harness.checkIntList "unknown term -> []"
                 ([], I.postings corpus "elephant")
      val () = Harness.checkIntList "empty-string term -> []"
                 ([], I.postings corpus "")
      val () = Harness.checkIntList "query Term \"\" -> []"
                 ([], I.query corpus (I.Term ""))

      val () = Harness.section "ascending, de-duplicated ordering"
      (* "the" appears twice in docs 1,2,4 but each doc id is listed once. *)
      val () = Harness.checkIntList "repeated token -> id once"
                 ([1, 2, 4], I.postings corpus "the")
      (* Insert docs out of order; postings must still come back ascending. *)
      val outOfOrder =
        fromDocs
          [ (5, tokens "alpha")
          , (2, tokens "alpha")
          , (9, tokens "alpha")
          , (1, tokens "alpha") ]
      val () = Harness.checkIntList "out-of-order inserts sort ascending"
                 ([1, 2, 5, 9], I.postings outOfOrder "alpha")

      val () = Harness.section "addDoc last-write-wins"
      val replaced =
        I.addDoc (fromDocs [(7, tokens "old words here")]) 7 (tokens "fresh terms")
      val () = Harness.checkIntList "replaced doc loses old term"
                 ([], I.postings replaced "old")
      val () = Harness.checkIntList "replaced doc gains new term"
                 ([7], I.postings replaced "fresh")

      val () = Harness.section "empty token list adds a doc to the universe"
      val withEmpty = I.addDoc corpus 8 []
      (* Doc 8 has no terms, so it adds nothing to any postings list ... *)
      val () = Harness.checkIntList "empty doc adds no postings"
                 ([1, 2, 4], I.postings withEmpty "the")
      (* ... but it is part of the universe, so Not picks it up. *)
      val () = Harness.checkIntList "empty doc is in Not universe"
                 ([3, 8], I.query withEmpty (I.Not (I.Term "the")))
    in
      ()
    end
end
