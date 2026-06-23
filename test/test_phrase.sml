(* test_phrase.sml -- positional phrase matching: tokens must be adjacent and
   in order.

   positions in the fixed corpus (see Support):
     1: the/0 cat/1 sat/2 on/3 the/4 mat/5
     2: the/0 dog/1 sat/2 on/3 the/4 log/5
     3: cats/0 and/1 dogs/2
     4: the/0 cat/1 and/2 the/3 dog/4 *)

structure PhraseTests =
struct
  open Support
  structure I = InvertedIndex

  fun phrase idx ts = I.query idx (I.Phrase (tokens ts))

  fun run () =
    let
      val () = Harness.section "two-token phrases"
      (* doc1 the/0 cat/1 ; doc4 the/0 cat/1 *)
      val () = Harness.checkIntList "\"the cat\" = [1,4]"
                 ([1, 4], phrase corpus "the cat")
      (* doc2 the/0 dog/1 ; doc4 the/3 dog/4 *)
      val () = Harness.checkIntList "\"the dog\" = [2,4]"
                 ([2, 4], phrase corpus "the dog")
      (* doc1 only: cat/1 sat/2 *)
      val () = Harness.checkIntList "\"cat sat\" = [1]"
                 ([1], phrase corpus "cat sat")
      (* doc4 only: cat/1 and/2 *)
      val () = Harness.checkIntList "\"cat and\" = [4]"
                 ([4], phrase corpus "cat and")
      (* doc1 only: the/4 mat/5 *)
      val () = Harness.checkIntList "\"the mat\" = [1]"
                 ([1], phrase corpus "the mat")

      val () = Harness.section "order matters (adjacency is directional)"
      (* "cat the": doc1/doc4 have the before cat, not after -> no match *)
      val () = Harness.checkIntList "\"cat the\" = []"
                 ([], phrase corpus "cat the")
      (* "dog the": never adjacent in that order *)
      val () = Harness.checkIntList "\"dog the\" = []"
                 ([], phrase corpus "dog the")

      val () = Harness.section "longer phrases"
      (* doc1 sat/2 on/3 the/4 ; doc2 sat/2 on/3 the/4 *)
      val () = Harness.checkIntList "\"sat on the\" = [1,2]"
                 ([1, 2], phrase corpus "sat on the")
      (* doc1 the/0 cat/1 sat/2 *)
      val () = Harness.checkIntList "\"the cat sat\" = [1]"
                 ([1], phrase corpus "the cat sat")
      (* doc4 the/0 cat/1 and/2 the/3 dog/4 -- whole document as a phrase *)
      val () = Harness.checkIntList "\"the cat and the dog\" = [4]"
                 ([4], phrase corpus "the cat and the dog")
      (* present tokens but never contiguous in this order *)
      val () = Harness.checkIntList "\"cat sat the\" = []"
                 ([], phrase corpus "cat sat the")

      val () = Harness.section "phrase with a repeated token boundary"
      (* "the cat" then nothing forcing the second "the" -- check a phrase that
         spans a repeated word: doc4 has the/0 cat/1 and/2 the/3 dog/4, so
         "and the dog" = and/2 the/3 dog/4 *)
      val () = Harness.checkIntList "\"and the dog\" = [4]"
                 ([4], phrase corpus "and the dog")
      (* "and the" : doc4 and/2 the/3 -> [4] (doc3 has and/1 but no the) *)
      val () = Harness.checkIntList "\"and the\" = [4]"
                 ([4], phrase corpus "and the")

      val () = Harness.section "single-token phrase = Term"
      val () = Harness.checkIntList "Phrase [\"the\"] = postings the"
                 (I.postings corpus "the", phrase corpus "the")
      val () = Harness.checkIntList "Phrase [\"cat\"] = [1,4]"
                 ([1, 4], phrase corpus "cat")

      val () = Harness.section "empty phrase matches all added docs"
      (* universe = {1,2,3,4}, ascending *)
      val () = Harness.checkIntList "empty phrase = whole universe"
                 ([1, 2, 3, 4], I.query corpus (I.Phrase []))
      val () = Harness.checkIntList "empty phrase on empty index = []"
                 ([], I.query I.empty (I.Phrase []))

      val () = Harness.section "phrase with an unknown token = []"
      val () = Harness.checkIntList "\"the elephant\" = []"
                 ([], phrase corpus "the elephant")

      val () = Harness.section "phrase composes inside boolean queries"
      (* (Phrase "the cat" = {1,4}) AND (Term dog = {2,4}) = {4} *)
      val () = Harness.checkIntList "(\"the cat\") AND dog = [4]"
                 ([4], I.query corpus
                         (I.And (I.Phrase (tokens "the cat"), I.Term "dog")))
      (* NOT (Phrase "sat on the") = universe \ {1,2} = {3,4} *)
      val () = Harness.checkIntList "NOT \"sat on the\" = [3,4]"
                 ([3, 4], I.query corpus
                            (I.Not (I.Phrase (tokens "sat on the"))))
    in
      ()
    end
end
