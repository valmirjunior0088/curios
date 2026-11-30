# A witness spreads a base dictionary its members override

**Not refined yet.** A witness is derived whole or written whole: `satisfy C(T) { .. }` holds the dots alone, so a type that wants its order derived but its `lt` written, or its order read off a projection, writes every member and every law by hand. A concept's literal already spreads a base dictionary its members override, and a witness's body, the same literal, takes the dots alone: the spread there — the derived dictionary where `..` is bare, an expression's where one follows — makes both one form, and the expression's is the foundation of what stands in Curios where code generation stands in other languages. It waits on the questions below.

## What is missing today

- `{ .. }` derives a whole body, and entries beside the dots are rejected because a derivation writes "each method over the one comparison it wrote and each law's proof of the method it wrote, and a written entry beside the rest would part them from it" ([A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md)).
- A concept's literal takes the spread and a witness's body refuses it. Over `d: Ord(Nat)`, `Ord { ..d }` checks, and so does `Ord { ..d, lt(a, b) => Ordering/is_lt(Ord/ord(@Nat, use d, a, b)), is_lt(_, _) => Eq/refl() }`, a literal's update as [Structure update](../../language.md#structure-update) states one; `satisfy Eql(Meters) { ..derive }` is a `syntax error` at the name after the dots, `` expected: `}` `` (`curios-surface`'s `a_witness_takes_a_block_of_its_entries_or_of_the_dots_alone`). Each is checked on standard input at `395cb3567`, as is every probe below.
- So a witness given by another dictionary writes every member and every law. Five `Ord` witnesses of `/std` read their order off a projection — `Str`'s off `to_bytes`, `Uuid`'s off `bytes`, `Char`'s off `code`, `Byte`'s off `to_nat` and `Str/At`'s off `offset` — eight members each, every law taken from the projection's order and `eq` through a proof that the projection is injective, `eq_of_bytes`, `eq_of_code` and `eq_of_offset` among them, and the `Eql` witnesses of `Uuid`, `Set`, `Path` and `Str/At` are written the same way.
- A dictionary a function answers has no place in a witness either. A function whose parameters are all hidden or `use` stands bare where a dictionary is expected, `derive`, `derive()` and `derive(@Shade)` alike, so a derivation a library writes is an expression of the witness's type; the witness takes it a member at a time, `eql(a, b) => Eql/eql(@Shade, use derive(), a, b)`, and each law the same.

## Peers

- **Scala 3** defines its derivation as the spread of an expression would: `case class Point(x: Int, y: Int) derives Ordering` is `given Ordering[Point] = Ordering.derived` in the companion, `derived` a method the type class's own companion declares ([reference](https://scala-lang.org/api/docs/contextual/derivation.html)), so which classes derive is a library's to say.
- **Haskell** takes an instance from another type of one representation, `deriving … via`, coerced by the compiler ([Blöndal, Löh and Scott, Haskell 2018](https://kosmikus.org/DerivingVia/)): a witness given by another dictionary, where the way across is a coercion the compiler holds and here a projection with the proof that it is injective.
- **Haskell and Rust** let an instance write some members and take the rest, and what it takes reads what it wrote: `Ord`'s defaults give `<=` from a written `compare` and `compare` from a written `<=` ([`Data.Ord`](https://hackage.haskell.org/package/base/docs/Data-Ord.html)), and `PartialOrd` provides `lt`, `le`, `gt` and `ge` from the required `partial_cmp` ([`PartialOrd`](https://doc.rust-lang.org/std/cmp/trait.PartialOrd.html)). Neither holds the pairing to a law: an instance that writes both writes two answers nothing compares.

## Known

- **A law is checked against the members a literal ends with.** `Ord { ..d, lt(_, _) => false }` is refused as a `type mismatch` between the `is_lt` the base holds, stated of `Ord/lt(@_, use d, a, b)`, and the law over the written `lt`, stated of `false`. The refusal stands at the whole literal and names no field.
- **A function proves a concept's laws once, from the dictionary it reads.** An `Eql(A)` read off `f: (A) -> B` with a proof that `f` is injective checks, `eql` and `refl` the image's and `eq` that proof over the image's `eq`, and a witness of `Eql(Meters)` forwarding each member to it over `(m) => m.0` checks. `/std` has no such function, for `Eql` or for `Ord`.
- **A base that reaches the witness's own entry through a function's answer serves a concept with no law, and no other.** A function giving `Eql(A)` from a representation of `A`, a sum of its constructors' payloads, and that representation's `Eql`, each law proved of it once, serves `induct Shade | light(Nat) | dark(Nat, Nat) end`. At `induct Tree | leaf(Nat) | node(Tree, Tree) end`, whose representation holds `Tree`, the witness forwarding to it is refused, `may not terminate`: "a proof in `/stdin/witness~/std/ops/Eql(/stdin/Tree)` reaches the witness of `Eql` for head `Tree`, which is not known to terminate". The function compares what a conversion of each value answers and no case of the value, so the recursion through the entry descends on nothing ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)). A concept of one method and no law, forwarded the same way at `Tree`, checks and runs.

## Goal

`satisfy C(T) { ..base, members }`: the base a dictionary of `C(T)`, the derived one where `..` is bare and the expression's where one follows, each written member overriding the base's, and the laws checked against the members the witness ends with.

## Settled

- A witness's body stays the braces of the concept literal it is. Its premises are its signature's, `satisfy (@A: Type, use Ord(A)) -> Ord(Tree(A)) { .. }`, as [A function's body follows its arrow](../../design/surface/a-functions-body-follows-its-arrow.md) states.
- The spread is an update's: `..` first, then the written members.
- A law is a field, so an override that breaks a law the members left from the base state is refused at that law, as a literal's is today: a written `lt` beside a base's `ord` stands only under an `is_lt` proved of the two.
- The two bases are two doors of one form. The bare dots stay the compiler's own derivation; an expression's is the second, whatever a function answers, a library's derivation among them. A body it gives is a term of the witness's type, checked, certified and held to the concept's laws as a written one is, and no text is generated.
- The first delivery may be restricted. It is worth taking where it removes hand-written witnesses of `/std` with none of the confusing behaviour code generation has in other languages, and what it does not serve grows from it afterwards: a foundation that holds comes before its reach. A description of a type the compiler writes, for a library's function to read, is one such growth and no part of this specification.

## Open

- Whether a derived base reads the members written beside it, a derived `lt` over a written `ord`, or only its own: the first makes a partial derivation compose, and is what the rejection weighed; the second keeps a derivation independent of what is written beside it. An expression's base is a value before any member is read, so the question is the bare dots' alone.
- What a computed base states for its laws: `Ord/on`'s projection and the proof it is injective. `Eql`'s is written and checks ([Known](#known)); `Ord`'s five laws through a projection are not.
- Whether `..expr` stands at a registered key with any dictionary of that key, another witness's included.
- Whether a base that reaches the witness's own entry is this form's to serve where the concept has laws, which it is not today ([Known](#known)), or is left out of the first delivery.
- Whether a broken law's refusal names the law: a literal's stands at the literal and shows the two types.

## Stages

1. **The decisions.** The questions answered, with `Ord(Version)` written each way they leave open.
2. **The spread in a witness body.** `..` bare and `..expr`, members overriding, laws checked against the result. Check: `Ord(Version)` derived with a written `lt`; an override that breaks `is_lt` refused at that law; an order read off a projection through `Ord/on`.
3. **`/std`'s projected witnesses.** The five `Ord` witnesses and the four `Eql` witnesses [What is missing today](#what-is-missing-today) names, each a spread of its projection's. Check: `/std` builds and each subject's `tests` module passes.

## Verification and retirement

Retired once a witness body spreads a base dictionary and `/std`'s projected witnesses are written by it, with [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md) restated to the spread and its rejection of entries beside the dots revisited.
