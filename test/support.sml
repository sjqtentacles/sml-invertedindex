(* support.sml -- shared helpers for the sml-invertedindex tests.

   Index answers are exact integer-list sets, so comparisons use the harness's
   structural `checkIntList`/`checkStringList` rather than any epsilon: there is
   no floating point anywhere in this library. The helpers here only build a
   couple of fixed corpora that several suites reuse, keeping the per-suite
   files focused on the assertions. *)

structure Support =
struct
  structure I = InvertedIndex

  (* Build an index from an association list of (docid, tokens). Docs are added
     left-to-right, so later duplicate ids overwrite earlier ones. *)
  fun fromDocs docs =
    List.foldl (fn ((id, toks), idx) => I.addDoc idx id toks) I.empty docs

  fun tokens s = String.tokens (fn c => c = #" ") s

  (* A small fixed corpus reused across suites:
       1: "the cat sat on the mat"
       2: "the dog sat on the log"
       3: "cats and dogs"
       4: "the cat and the dog"  *)
  val corpus =
    fromDocs
      [ (1, tokens "the cat sat on the mat")
      , (2, tokens "the dog sat on the log")
      , (3, tokens "cats and dogs")
      , (4, tokens "the cat and the dog") ]
end
