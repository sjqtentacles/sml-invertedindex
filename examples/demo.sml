(* demo.sml

   A tour of `sml-invertedindex`: builds a tiny document collection, then runs
   postings lookups, boolean queries (AND/OR/NOT), and positional phrase
   queries against it. The output is fully deterministic and byte-identical
   across MLton and Poly/ML -- no clocks, no randomness.

   Build and run with `make example`. *)

structure I = InvertedIndex

fun line s = print (s ^ "\n")
fun tokens s = String.tokens (fn c => c = #" ") s
fun ids xs = "[" ^ String.concatWith ", " (List.map Int.toString xs) ^ "]"

(* The corpus: docid -> sentence. *)
val docs =
  [ (1, "the quick brown fox jumps over the lazy dog")
  , (2, "the lazy dog sleeps in the sun")
  , (3, "a quick brown cat watches the fox")
  , (4, "the dog and the fox are friends")
  , (5, "brown bears love honey") ]

val index =
  List.foldl (fn ((id, text), idx) => I.addDoc idx id (tokens text)) I.empty docs

val () = line "=== sml-invertedindex demo ===================================="
val () = line ""
val () = line "Corpus (docid: text)"
val () = List.app (fn (id, t) => line ("  " ^ Int.toString id ^ ": " ^ t)) docs
val () = line ""

val () = line "Postings (sorted doc ids containing the term)"
val () = line ("  the    -> " ^ ids (I.postings index "the"))
val () = line ("  brown  -> " ^ ids (I.postings index "brown"))
val () = line ("  fox    -> " ^ ids (I.postings index "fox"))
val () = line ("  dog    -> " ^ ids (I.postings index "dog"))
val () = line ("  quick  -> " ^ ids (I.postings index "quick"))
val () = line ("  zebra  -> " ^ ids (I.postings index "zebra") ^ "   (unknown term)")
val () = line ""

val () = line "Boolean queries"
val () = line ("  brown AND fox        -> "
               ^ ids (I.query index (I.And (I.Term "brown", I.Term "fox"))))
val () = line ("  dog OR cat           -> "
               ^ ids (I.query index (I.Or (I.Term "dog", I.Term "cat"))))
val () = line ("  NOT the              -> "
               ^ ids (I.query index (I.Not (I.Term "the"))))
val () = line ("  fox AND NOT quick    -> "
               ^ ids (I.query index
                        (I.And (I.Term "fox", I.Not (I.Term "quick")))))
val () = line ("  (quick OR lazy) AND dog -> "
               ^ ids (I.query index
                        (I.And (I.Or (I.Term "quick", I.Term "lazy"),
                                I.Term "dog"))))
val () = line ""

val () = line "Phrase queries (tokens must be adjacent, in order)"
val () = line ("  \"brown fox\"          -> "
               ^ ids (I.query index (I.Phrase (tokens "brown fox"))))
val () = line ("  \"quick brown\"        -> "
               ^ ids (I.query index (I.Phrase (tokens "quick brown"))))
val () = line ("  \"the lazy dog\"       -> "
               ^ ids (I.query index (I.Phrase (tokens "the lazy dog"))))
val () = line ("  \"fox brown\"          -> "
               ^ ids (I.query index (I.Phrase (tokens "fox brown")))
               ^ "   (wrong order)")
val () = line ("  \"the fox\" AND dog    -> "
               ^ ids (I.query index
                        (I.And (I.Phrase (tokens "the fox"), I.Term "dog"))))
val () = line ""
val () = line "==============================================================="
