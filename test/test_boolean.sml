(* test_boolean.sml -- AND / OR / NOT set algebra against the fixed corpus.

   term postings (see Support):
     the  -> {1,2,4}    cat -> {1,4}    dog -> {2,4}
     sat  -> {1,2}      and -> {3,4}    mat -> {1}     log -> {2}
   universe of added docs = {1,2,3,4} *)

structure BooleanTests =
struct
  open Support
  structure I = InvertedIndex

  val Term = I.Term
  val And = I.And
  val Or = I.Or
  val Not = I.Not

  fun run () =
    let
      val () = Harness.section "AND = intersection"
      (* {1,4} ∩ {2,4} = {4} *)
      val () = Harness.checkIntList "cat AND dog = [4]"
                 ([4], I.query corpus (And (Term "cat", Term "dog")))
      (* {1,2,4} ∩ {1,2} = {1,2} *)
      val () = Harness.checkIntList "the AND sat = [1,2]"
                 ([1, 2], I.query corpus (And (Term "the", Term "sat")))
      (* disjoint: {1} ∩ {2} = {} *)
      val () = Harness.checkIntList "mat AND log = []"
                 ([], I.query corpus (And (Term "mat", Term "log")))

      val () = Harness.section "OR = union"
      (* {1,4} ∪ {2,4} = {1,2,4} *)
      val () = Harness.checkIntList "cat OR dog = [1,2,4]"
                 ([1, 2, 4], I.query corpus (Or (Term "cat", Term "dog")))
      (* {1} ∪ {2} = {1,2} *)
      val () = Harness.checkIntList "mat OR log = [1,2]"
                 ([1, 2], I.query corpus (Or (Term "mat", Term "log")))
      (* OR with an unknown term is identity. *)
      val () = Harness.checkIntList "and OR unknown = [3,4]"
                 ([3, 4], I.query corpus (Or (Term "and", Term "zzz")))

      val () = Harness.section "NOT = complement within universe"
      (* universe {1,2,3,4} \ {1,2,4} = {3} *)
      val () = Harness.checkIntList "NOT the = [3]"
                 ([3], I.query corpus (Not (Term "the")))
      (* universe \ {1,4} = {2,3} *)
      val () = Harness.checkIntList "NOT cat = [2,3]"
                 ([2, 3], I.query corpus (Not (Term "cat")))
      (* NOT of an unknown term = whole universe. *)
      val () = Harness.checkIntList "NOT unknown = whole universe"
                 ([1, 2, 3, 4], I.query corpus (Not (Term "zzz")))
      (* double negation. *)
      val () = Harness.checkIntList "NOT (NOT cat) = [1,4]"
                 ([1, 4], I.query corpus (Not (Not (Term "cat"))))

      val () = Harness.section "De Morgan and composed expressions"
      (* NOT (cat OR dog) = universe \ {1,2,4} = {3} *)
      val () = Harness.checkIntList "NOT (cat OR dog) = [3]"
                 ([3], I.query corpus (Not (Or (Term "cat", Term "dog"))))
      (* (NOT cat) AND (NOT dog) = {2,3} ∩ {1,3} = {3}  (De Morgan agrees) *)
      val () = Harness.checkIntList "(NOT cat) AND (NOT dog) = [3]"
                 ([3], I.query corpus
                         (And (Not (Term "cat"), Not (Term "dog"))))
      (* the AND (NOT cat): {1,2,4} ∩ ({2,3}) = {2} *)
      val () = Harness.checkIntList "the AND NOT cat = [2]"
                 ([2], I.query corpus (And (Term "the", Not (Term "cat"))))
      (* (cat OR and) AND the : ({1,4}∪{3,4}={1,3,4}) ∩ {1,2,4} = {1,4} *)
      val () = Harness.checkIntList "(cat OR and) AND the = [1,4]"
                 ([1, 4], I.query corpus
                            (And (Or (Term "cat", Term "and"), Term "the")))

      val () = Harness.section "NOT relative to universe only"
      (* Adding a fresh doc 10 enlarges the universe; NOT now includes it. *)
      val bigger = I.addDoc corpus 10 (tokens "isolated token")
      val () = Harness.checkIntList "NOT the with new doc = [3,10]"
                 ([3, 10], I.query bigger (Not (Term "the")))
      (* The original universe never saw doc 10, so its NOT is unchanged. *)
      val () = Harness.checkIntList "original NOT the still = [3]"
                 ([3], I.query corpus (Not (Term "the")))
    in
      ()
    end
end
