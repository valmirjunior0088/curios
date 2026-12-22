# A report reads a value as its reader wrote it

**A bug.** A report takes a value apart where its reader wrote it whole. A text and a character are structures of `/std` that a literal builds, a literal pattern is a dispatch on a field of one, and one function alone puts a literal back, a text's, among the terms a report shows (`string_literal`, `curios-surface/src/from_core.rs`). Every other reader of a value works on what the literal built: the pair a mismatch parted on, a character wherever one is shown, the facts a refused bound or a missing arm lists, and the scope of a goal. The pair's route also goes on into a representation closed where its reader stands, and states the values of fields they cannot name. Each line below is seen with the compiler built from `47bd0d017`, unless it names another.

**Its next step is a delivery, stage 1.** [A refusal that rests on a definition not known to terminate gives one account of it](103-a-refusal-that-rests-on-a-definition-not-known-to-terminate-gives-one-account-of-it.md) rewords the same report of a refused bound over `report.rs` and `error/display.rs`: whichever of the two lands second states its checks over the other's words.

## What is wrong today

**The pair a mismatch parted on is found beneath what its reader wrote.** `parting` (`curios-elab/src/report.rs`) follows the route of the refused comparison down and takes the deepest pair whose two sides its reader can write (`reader_writes`). It asks that of the two terms, and never of the way down to them.

- Beneath a literal. `Eq/refl()` at `Eq()("abc", "b")` reads `` `0x[0x61, 0x62, 0x63]` and `0x[0x62]` differ `` under sides that show both texts, and at `Eq()(["ab", "c"], ["ab", "d"])` `` `0x[0x63]` and `0x[0x64]` differ ``. Over `pub let told(n: Str) -> Str => Str/concat(n, "bc");`, at `Eq()(told("a"), "b")`, the same bytes are the one line that says what `told("a")` comes to, and where `told` appends 64 characters that line is 455 characters long, every byte spelled, while a report elides a text past 64 characters. At `Eq()('a', 'b')` it reads `` `97` and `98` differ ``, and over `s: Str`, at `Eq()(s, "b")`, `` `0x[0x62]` and `s.bytes` differ ``, its two sides in the other order than the report's.
- Through a closed representation. Over `pub struct Sealed: Type { inner: Nat, twice: Nat }` and `pub let make(n: Nat) -> Sealed => Sealed { inner = n + 1, twice = n + n };` in a module `m`, a reader outside `m` is told at `Eq()(m/make(1), m/make(2))` `` `2` and `3` differ, with `m/make` unfolded ``: the values of a field they can neither read nor name, and nothing of `twice`, which differs too. At `Eq()(Duration/of_secs(+1), Duration/of_secs(+2))` it reads `` `+1000000000` and `+2000000000` differ ``, and at `Eq()(Set/of_list([1]), Set/of_list([2]))` `` `1` and `2` differ, with `Set/of_list` and `Map/insert` unfolded ``.
- Control: at `Eq()(-5, -6)` it reads `` `-5` and `-6` differ ``, and over `pub let double(n: Nat) -> Nat => n + n;`, at `Eq()(double(1), 3)`, `` `2` and `3` differ, with `double` unfolded ``.

**A character is shown as its structure.** `Eq/refl()` at `Eq()('a', 'b')` is told `` expected: `Eq(@Char)(Char { 97 }, Char { 98 })` ``, and a call `d('b')` whose bound `Holds(k == 'a')` fails is told `` nothing discharged `Holds(Char { 98 } == Char { 97 })` ``, where a text's reads `Holds("b" == "a")`. `Char { 97 }` is a program and means `'a'`, and nobody wrote it. The report's own reading of a text or a character it evaluates says a printer writes one as `"…"` or `'…'` (`spelled_texts`, `curios-elab/src/report.rs`); the printer reads a certified string so, and no certified character.

**The facts a refusal lists are the representation's.** A refused bound and a missing arm list the facts in scope, and those the procedure did not read (`fact_said`, `curios-elab/src/error/display.rs`).

- A text or a character that is merely in scope adds a line. `pub let a(s: Str, n: Nat) -> Byte => Byte/of_nat(n);` is told `` not read: a proof field, `s.valid`: `Str/Valid(s.bytes)` `` between its bound and the counterexample, and a missing arm of a match on `n` beside a `name: Str` and a `k: Char` is told of both. The proof fields of what is in scope are gathered one level down wherever the representation is open (`curios-elab/src/entailment/facts.rs`), and a text's and a character's are open.
- An arm's key is named as a guard on the field its dispatch reads. Over `k: Char`, `match k | 'a' => 1 end` is told `` a guard's false arm, `k.code == 97`: `k.code != 97` `` and `` they all hold at `k.code = 0` ``; over a `Byte`'s `0x07`, `` `Byte/to_nat(y) == 7` `` and `` holding at `Byte/to_nat(y) = 0` ``; beneath `some('a')`, `` `?⁰.code == 97` ``; and over an `Int`'s `+3`, `` they all hold at `i = 0` ``, where an `Int`'s zero is written `+0`.
- A key is told as a guard whatever its type, in a line for each arm. `match n | 0 => 1 | 7 => 2 end` over `n: Nat`, which holds no guard, is told `` a guard's false arm, `n == 7`: `n != 7` `` and `` a guard's false arm, `n == 0`: `0 < n` ``; seen on 2026-12-22 with a compiler built from the housekeeping branches over `2d135ee13`.
- Control: over `n: Nat`, `match n | 5 => 1 end` reads `` they all hold at `n = 0` ``, and an arm no value reaches is told `` `'a'` is among them ``, the pattern as it is written.

**A goal in a text's arm lists binders nobody wrote.** `match s | "ab" => ? | _ => 0 end` reports the scope `s : Str`, `_ : Byte`, `_ : /std/Bytes`, `_ : Byte`, `_ : /std/Bytes`: what the match on the text's bytes opens, a pair a character. A blank its reader writes is not listed: `match p | (_, x) => ? end` reports `p` and `x`.

## How peers answer it

- **Rocq** states a literal's two directions in one declaration: a number or a string notation names the function that reads a token as a term and the one that prints a term as a token, and the printer puts the token back wherever such a term is shown ([Number notations and String notations](https://coq.inria.fr/refman/user-extensions/syntax-extensions.html); the uninterpretation is [`PrimNotations`](https://ocaml.org/p/rocq-runtime/9.2.0/rocq-runtime.interp/PrimNotations/index.html)'s).
- **GHC** names what no clause matches by the literals that were written: `Patterns not matched: p where p is not one of {1}` ([Haskell Discourse](https://discourse.haskell.org/t/what-does-1-mean-in-patterns-not-matched-p-where-p-is-not-one-of-1/3561), and [GHC #13256](https://gitlab.haskell.org/ghc/ghc/-/issues/13256) over a numeral).
- **Rust** leaves a field private where the match stands out of the value it reports: `` pattern `Some(Private { misc: true, .. })` not covered `` ([`match-privately-empty`](https://rust.googlesource.com/rust/+/HEAD/tests/ui/pattern/usefulness/match-privately-empty.rs)).
- **Idris 2** keeps a definition from its checker outside the module: `export` gives a name's type and `public export` the whole definition, so a comparison there cannot open what it may not see ([Modules and Namespaces](https://idris2.readthedocs.io/en/latest/tutorial/modules.html)).
- **To adopt:** Rocq's pairing, with one owner for a literal's printing as for its reading; GHC's naming of the literals written; Rust's rule for a field its reader cannot see. **Not for this specification:** Idris 2's rule, which changes what converts. Privacy in Curios scopes what a program may name ([Privacy is scoped to a subtree](../../design/surface/privacy-is-scoped-to-a-subtree.md)), and a comparison reads through a closed representation, as the pairs above show, so what it met there is the report's to keep back.

## The design

- **A report reads a value at the grain its reader wrote it.** [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states it: a literal is one value, a representation is taken apart only where its reader can take it apart, and what a lowering opened to read a pattern is nobody's writing.
- **One question says what is written whole** (`curios-elab/src/report.rs`): a text or a character, a structure of either carrier the registry names (`SyntaxRegistry::string` and `character`), built or written, since a report shows a built one as the literal it comes to; or a structure or a constructor of a representation closed where the reader stands. A text or a character built over a variable comes to no literal, and its pair is the one posed, before the step that built it. The route of a pair ends at it, the facts read no field off it, and a valuation assigns it whole. `spelled_texts` asks the same question of the two carriers today, in words of its own.
- **One function spells a certified literal** (`curios-surface/src/from_core.rs`): a `Str` over literal bytes is `"…"`, and a `Char` over a literal code point is `'…'`, by its escape where the character is no printing one. `Spelling` holds both declarations, as it holds the string's.
- **A fact is named by what its reader wrote.** The keys that failed of one value are one line, by the literals written: `` `k` is none of `'a'`, `'b'` ``, in GHC's manner. A value with no name to show, as the one beneath `some('a')`, has a line for each of its arms: `` an arm not taken, `'a'` ``. A guard its author wrote is told as a guard still. A valuation assigns the scrutinee as it is written and the value as its literal: `` `k = '\u{0}'` ``, `` `y = 0x00` ``, `` `i = +0` ``.
- **A goal's scope is the binders its reader wrote.** One the match compiler opened carries no written name and is not listed.
- **A text and a character keep an open representation.** Every stage stands either way, and whether [a string literal is a transparent value](../../design/surface/a-literal-is-realized-by-its-expected-type.md) is the library's question, asked by itself.

**Rejected** (decided by the user on 2026-12-22). A line for each arm, `` an arm not taken, `'a'` ``, wherever the value has a name: twenty arms are twenty lines, and beneath a nested match a line does not say which value its literal was for. A comparison over the value, `` `k != 'a'` ``: a line for each arm still, and an operator the program has not, which a type without the concept could not write.

## Stage 1: the pair stops at what its reader wrote whole

The question, and the route asking it at each step: a pair with a side written whole is the last of its route. First, since it is the one defect that shows what its reader may not see.

**Check.** Tests of the report's text beside `curios-pipeline/src/tests/diagnostic/mismatch.rs`: `` `"abc"` and `"b"` differ `` at the two literals, the same with `` , with `told` unfolded ``, `` `"c"` and `"d"` differ `` in the list, `` `"abc"` and `"abd"` differ, with `Str/concat` unfolded `` between `Str/concat("ab", "c")` and `Str/concat("ab", "d")`, `` `s` and `"b"` differ ``, and `` `m/make(1)` and `m/make(2)` differ ``, `` `Duration/of_secs(+1)` and `Duration/of_secs(+2)` differ `` and the set's, each with no field's value. Over `s: Str`, `Str/concat(s, "a")` and `Str/concat(s, "b")` differ in a line that spells no bytes, where today it spells `0x[0x61]` and `0x[0x62]`. Where `told` appends 64 characters the line states the text elided as a side's is, and none of its bytes. The control's two lines stand, and so does every pair the suite holds today.

## Stage 2: a character is spelled as its literal

**Check.** The sides at `Eq()('a', 'b')` read `'a'` and `'b'`, the bound reads `Holds('b' == 'a')`, and the pair of stage 1 reads `` `'a'` and `'b'` differ ``. A character that is no printing one reads back by its escape. The sweep that reads the library back (`curios-pipeline/src/standard/tests.rs`) lists no `let` it did not list before.

## Stage 3: the facts of a refusal are its reader's

No field is read off a text or a character, the keys that failed of one value are one line, and a valuation assigns what is written. A valuation's atoms are shown, with every other term of a refusal, by `resolved_for_display` (`curios-elab/src/report.rs`) where the report is settled (`Refusal::show`, `curios-elab/src/entailment/report.rs`), so what this stage asks of an atom is asked of that function.

**Check.** The bound of `a(s: Str, n: Nat)` above is refused with no line on `s`. The missing arms above read `` `k` is none of `'a'` `` and `` they all hold at `k = '\u{0}'` ``, the byte's `` `y` is none of `0x07` `` and `` `y = 0x00` ``, the integer's `` `i` is none of `+3` `` and `` `i = +0` ``, and the `Nat`'s `` `n` is none of `0`, `7` ``. Two nested matches read a line for each of their values, and the key beneath `some('a')` `` an arm not taken, `'a'` ``. A proof field of a program's own structure, open where the bound stands and not read, is listed as it is today, and so is a guard an author wrote, `| k, k == 5 => …`, the control.

## Stage 4: a goal's scope is its reader's binders

**Check.** The goal in the arm `"ab"` reports `s : Str` alone, and the goal beside a written blank is as it is today.

## Retirement

[A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states the rule and where a pair's route ends; `documentation/usage.md` is held to what a mismatch, a refused bound, a missing arm and a goal now print; `curios-elab`'s decision on a refusal's report names the one question. Once stage 4 lands, the specification is deleted.
