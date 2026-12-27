# A witness spreads a base dictionary its members override

**Not refined yet.** A witness is derived whole or written whole: `satisfy C(T) { .. }` holds the dots alone, so a type that wants its equality's laws derived but one payload compared its own way, or its order read off a projection, writes every member and every law by hand. A concept's literal already spreads a base dictionary its members override, and a witness's body, the same literal, takes the dots alone: the spread there — the derived dictionary where `..` is bare, an expression's where one follows — makes both one form, and the expression's is the foundation of what stands in Curios where code generation stands in other languages. It waits on the questions below.

## What is missing today

- `{ .. }` derives a whole body, and entries beside the dots are rejected because a derivation writes "each method over the one comparison it wrote and each law's proof of the method it wrote, and a written entry beside the rest would part them from it" ([A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md)).
- A concept's literal takes the spread and a witness's body refuses it. Over `d: Ord(Nat)` and `c: Cmp(Nat)`, `Ord { ..d }` checks, and so does `Cmp { ..c, lt(a, b) => Ordering/is_lt(Ord/ord(@Nat, use d, a, b)) }`, a literal's update as [Structure update](../../language.md#structure-update) states one; `satisfy Eql(Meters) { ..derive }` is a `syntax error` at the name after the dots, `` expected: `}` `` (`curios-surface`'s `a_witness_takes_a_block_of_its_entries_or_of_the_dots_alone`). Each is checked on standard input at `25dc60b49`, as is every probe below.
- So a witness given by another dictionary writes every member and every law. Five `Ord` witnesses of `/std` read their order off a projection — `Str`'s off `to_bytes`, `Bytes/Sized`'s off `bytes`, `Char`'s off `code`, `Byte`'s off `to_nat` and `Str/At`'s off `offset` — each a `Cmp` of two members, an `Ord` of one and an `Ord/Lawful` of five, every law taken from the projection's order and `eq` through a proof that the projection is injective, `eq_of_bytes`, `eq_of_code` and `eq_of_offset` among them, and the `Eql` and `Eql/Lawful` witnesses of the same five and of `Set`, `Path` and `List/Sized` are written the same way.
- A dictionary a function answers has no place in a witness either. A function whose parameters are all hidden or `use` stands bare where a dictionary is expected, `derive`, `derive()` and `derive(@Shade)` alike, so a derivation a library writes is an expression of the witness's type; the witness takes it a member at a time, `eql(a, b) => Eql/eql(@Shade, use derive(), a, b)`, and the witness of its laws each law the same.

## Peers

- **Scala 3** defines its derivation as the spread of an expression would: `case class Point(x: Int, y: Int) derives Ordering` is `given Ordering[Point] = Ordering.derived` in the companion, `derived` a method the type class's own companion declares ([reference](https://scala-lang.org/api/docs/contextual/derivation.html)), so which classes derive is a library's to say.
- **Haskell** takes an instance from another type of one representation, `deriving … via`, coerced by the compiler ([Blöndal, Löh and Scott, Haskell 2018](https://kosmikus.org/DerivingVia/)): a witness given by another dictionary, where the way across is a coercion the compiler holds and here a projection with the proof that it is injective.
- **Haskell and Rust** let an instance write some members and take the rest, and what it takes reads what it wrote: `Ord`'s defaults give `<=` from a written `compare` and `compare` from a written `<=` ([`Data.Ord`](https://hackage.haskell.org/package/base/docs/Data-Ord.html)), and `PartialOrd` provides `lt`, `le`, `gt` and `ge` from the required `partial_cmp` ([`PartialOrd`](https://doc.rust-lang.org/std/cmp/trait.PartialOrd.html)). Neither holds the pairing to a law: an instance that writes both writes two answers nothing compares.

## Known

- **A law is checked against the dictionary it is of.** `Cmp { ..c, lt(_, _) => false }` checks, holding no law, and laws over an order whose `Cmp` it is, each read off `Nat`'s, are refused at `is_lt`, a `term mismatch` between `a < b`, which `Nat`'s is of, and `false`.
- **A function proves a concept's laws once, from the dictionary it reads.** An `Eql(A)` read off `f: (A) -> B` checks, and so do its laws, an `Eql/Lawful(A)` over it from a proof that `f` is injective, `refl` the image's and `eq` that proof over the image's `eq`. A witness of `Eql(Meters)` and one of `Eql/Lawful(Meters)`, each forwarding to them over `(m) => m.0`, check. `/std` has no such function, for `Eql` or for `Ord`.
- **A base that reaches the witness's own entry through a function's answer serves an operation, and not its laws.** A function giving `Eql(A)` from a representation of `A`, a sum of its constructors' payloads, and that representation's `Eql`, and one giving its laws from a proof that the representation is injective, serve `induct Shade | light(Nat) | dark(Nat, Nat) end`, the equality and its laws. At `induct Tree | leaf(Nat) | node(Tree, Tree) end`, whose representation holds `Tree`, the equality forwarded to it checks and runs, and its laws forwarded the same way are refused, a `type mismatch`: "the witness of `Eql` for head `Tree` is kept folded: its recursion does not descend, so no type unfolds it". The function compares what a conversion of each value answers and no case of the value, so the recursion through the entry descends on nothing ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).

## Goal

`satisfy C(T) { ..base, members }`: the base a dictionary of `C(T)`, the derived one where `..` is bare and the expression's where one follows, each written member overriding the base's, and the laws checked against the members the witness ends with.

## Settled

- A witness's body stays the braces of the concept literal it is. Its premises are its signature's, `satisfy (@A: Type, use Ord(A)) -> Ord(Tree(A)) { .. }`, as [A function's body follows its arrow](../../design/surface/a-functions-body-follows-its-arrow.md) states.
- The spread is an update's: `..` first, then the written members.
- A law is a field of its concept's laws, so an override that breaks a law the base's laws state is refused at that law, as a literal's is today: a written `lt` beside a derived `ord` stands only where the laws asked of the two prove `is_lt` of them.
- The two bases are two doors of one form. The bare dots stay the compiler's own derivation; an expression's is the second, whatever a function answers, a library's derivation among them. A body it gives is a term of the witness's type, checked, certified and held to the concept's laws as a written one is, and no text is generated.
- The first delivery may be restricted. It is worth taking where it removes hand-written witnesses of `/std` with none of the confusing behaviour code generation has in other languages, and what it does not serve grows from it afterwards: a foundation that holds comes before its reach. A description of a type the compiler writes, for a library's function to read, is one such growth and no part of this specification.

## Open

- Whether a derived base reads the members written beside it or only its own: the first makes a partial derivation compose, and is what the rejection weighed; the second keeps a derivation independent of what is written beside it. Across two concepts the first holds already: a derived `Cmp` reads the `Ord` written beside it. An expression's base is a value before any member is read, so the question is the bare dots' alone.
- What a computed base states for its laws: `Ord/on`'s projection and the proof it is injective. `Eql/Lawful`'s is written and checks ([Known](#known)); `Ord/Lawful`'s five through a projection are not.
- Whether `..expr` stands at a registered key with any dictionary of that key, another witness's included.
- Whether a base that reaches the witness's own entry is this form's to serve where the concept has laws, which it is not today ([Known](#known)), or is left out of the first delivery.
- Whether a broken law's refusal names the law: a literal's stands at the literal and shows the two types.

## Stages

1. **The decisions.** The questions answered, with `Ord(Version)` written each way they leave open.
2. **The spread in a witness body.** `..` bare and `..expr`, members overriding, laws checked against the result. Check: `Ord(Version)` derived with a written `lt`; an override that breaks `is_lt` refused at that law; an order read off a projection through `Ord/on`.
3. **`/std`'s projected witnesses.** The five `Ord` witnesses and the eight `Eql` witnesses [What is missing today](#what-is-missing-today) names, each a spread of its projection's. Check: `/std` builds and each subject's `tests` module passes.

## Verification and retirement

Retired once a witness body spreads a base dictionary and `/std`'s projected witnesses are written by it, with [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md) restated to the spread and its rejection of entries beside the dots revisited.
