# `List` and `Str` state the laws a proof about them reaches for

**Not refined yet.** This specification reserves the theorems `/std/List` and `/std/Str` state of their own operations, for the proofs a program writes about the lists and texts it holds. It is not an implementation plan; its gate is a program whose proof reaches for a law no lemma states.

## What is missing

- **Many of `List`'s functions and nearly all of `Str`'s state no law.** `reverse`, `filter`, `take`, `drop`, `zip`, `range` and `replicate` are among those that carry no theorem, where `concat`, `length`, `get`, `set`, `map`, `fold`, `slice`, `all` and the two sorts each have a module of them, beside `Member`, `Pairwise`, `Permutation` and `ordered` (`curios-prelude-build/std/List/`). `take` and `drop` are slices, so `slice`'s laws reach them once unfolded. `/std/Str` states two, `eq_of_bytes` and `Str/length/concat`. No proof of the library has wanted the rest; a program's would.

## What is known

- **Peers hold hundreds.** Lean's core and Batteries, Agda's `Data.List.Properties`, Rocq's `Lists`, Dafny's `Std.Collections` and Verus's `seq_lib` each state the length, membership and composition laws a proof about a program's lists reaches for.
- **No law of a sequence is conversion's.** A concatenation's associativity and its right unit are `/std/List/concat`'s lemmas, cited as any other.
- **A law takes the form its kind calls for** ([Equality is decided where a decider exists and is `Eq` everywhere, joined by one law](../../design/theory/equality-is-decided-where-a-decider-exists-and-is-eq-everywhere-joined-by-one-law.md)): a length law a decided bound the elaborator discharges once stated, a membership law over elements with no decider an `Eq`.

## Open

- **Which laws first**: those the first programs that write such proofs reach for.
