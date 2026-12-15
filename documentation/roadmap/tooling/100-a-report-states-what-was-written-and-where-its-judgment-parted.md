# A report states what was written and where its judgment parted

A refusal leaves its reader to find where two types differ. Each term it shows reads as its reader wrote it, or could write it, and where the fault lies beneath what was written both sides are printed whole: `Eq/refl()` at `Eq()(f(a) + f(b), f(c) + f(b))` reads `inferred: Eq(@Nat)(f(a) + f(b), f(a) + f(b))` against `expected: Eq(@Nat)(f(a) + f(b), f(c) + f(b))`, and the reader compares them by eye for the pair the checker refused, `f(a)` against `f(c)`. A refusal that is no comparison states the type it read, or the type written, and never both.

**Its next step is a delivery, stage 4.** What it rests on was tried in a scratch copy over the suites of six crates. A refused comparison asked once more while its report is made is refused again, every time, so the pair is read by asking again, at a cost only a refusal pays. And a pair chosen by whether its reader can write it reads right where *the last before an unfolding that stalls* picks two stuck matches.

## What is wrong today

- **What the checker parted on is no part of a refusal.** A type mismatch holds the two sides its outermost comparison was handed (`Error::TypeMismatch`, `curios-elab/src/error.rs`), and a report shows each as it is held where its reader can write it (`resolved_for_display`, `curios-elab/src/report.rs`). So `Eq/refl()` at `Eq()(2 + 3, 6)` reads `Eq(@Nat)(2 + 3, 2 + 3)` against `Eq(@Nat)(2 + 3, 6)`, and the end of a stream a `Proc` did not pipe reads `Proc/Child/End(Proc/new("greet", []).stdout, Proc/Input)` against `Proc/Input`: the reader computes for themselves what the checker compared, `5` against `6` and `{}` against `Proc/Input`.
- **No rule of a display's own reads right alone.** Four were tried over the report suites of `curios-elab`, `curios-pipeline` and `curios` in a scratch copy: reduced at the head alone, a report shows forms no reader wrote, a closed head's reduction evaluating its arguments; each redex contracted and no name unfolded, a dictionary reads by its name and a mismatch no longer reads as it reduces, `Eq(@Nat)(2 + 3, 6)` for `Eq(@Nat)(5, 6)`; nothing reduced, every term reads as written and in eight reports a side is a call left standing where what it computes is the fault; and a name kept where its unfolding computes nothing reads an alias refused against its own body's shape as `Names()` against `List(Nat)`. A display that reduces guesses at the checker, and one that does not leaves the reader the checker's work.
- **A refusal that is no comparison states one side of its type or the other.** `applied: a term of type `Nat`` and `scrutinee: `List(Str)`` state the reduct alone where the program wrote `Count()` and `Names()`; `unexpected function` states `expected: `Names()``, the written type alone.

## How peers answer it

- **Rocq** states both types as written and the pair its unifier stopped on: `The term "t" has type "T" while it is expected to have type "U" (cannot unify "a" and "b")` ([the reference manual's errors](https://rocq-prover.org/doc/v9.1/refman/coq-exnindex.html), [`HoTT_coq_041.v`](https://sources.debian.org/src/coq/8.20.1%2Bdfsg-1/test-suite/bugs/HoTT_coq_041.v)), each first put in β-ι normal form, which contracts every redex and unfolds no constant (`Reductionops.nf_betaiota` in [`himsg.ml`](https://ocaml.org/p/coq/8.14.1/src/coq-core.vernac/himsg.ml.html)).
- **Agda** reports the pair conversion stopped on with its type, `a != b of type T`, beneath the expression being checked; two variables of one name print alike there ([the agda list, 2010](https://lists.chalmers.se/pipermail/agda/2010/001517.html), [2020](https://lists.chalmers.se/pipermail/agda/2020/011714.html)).
- **GHC** prints types as written and, under `-fprint-expanded-synonyms`, the same types with their synonyms expanded beside them ([the flag's commit](https://mail.haskell.org/pipermail/ghc-commits/2015-July/013973.html), [GHC #15043](https://gitlab.haskell.org/ghc/ghc/issues/15043)).
- **Idris 2** nests the two: `When unifying:` both types, and beneath it `Mismatch between: a and b`, the pair its unifier stopped on ([`Error.idr`](https://github.com/idris-lang/Idris2/blob/main/src/Idris/Error.idr), `WhenUnifying` over `CantConvert`).
- **Lean 4** prints both types whole, and where they read alike turns on explicit arguments along the path where they differ (`addPPExplicitToExposeDiff`, [`Check.lean`](https://github.com/leanprover/lean4/blob/master/src/Lean/Meta/Check.lean)), which its documentation calls "simple heuristics": a search by the display for what the checker found.
- **To adopt:** the sides as written, and the pair the checker stopped on.
- **To avoid:** a second print of both types whole, a pair in a spelling its reader cannot write, and a display that looks for the difference itself.

## What Curios holds that no peer does

- **The judgments name the pair.** Under `--judgments`, both checkers write each judgment of one declaration with its question and its outcome ([`curios-profile`'s *Four questions, three tools*](../../../curios-profile/README.md#four-questions-three-tools)). Of four mismatches read so, the refused root's last refused child, followed down, ends on the pair conversion parted on: `5 ≡ 6` for `Eq()(2 + 3, 6)`, `Str ≡ Nat` for a `Names()` at `List(Nat)`, `a ≡ c` after `f(a) ≡ f(c)` for the sum above. A refused child before the last is a question asked on the way, as a classing asks whether `f(a)` and `f(b)` are one atom.
- **The route is there too.** A name opened on the way is a judgment of outcome `reduced` beside the one that follows it, `List(Str) ≡ List(Nat)` beneath `Names() ≤ List(Nat)`.
- **A printer that declines what no program writes** (`Spelling::declined`, `curios-surface/src/spelling.rs`), so a pair is shown only in a spelling its reader can write.
- **What a reader can write is known where a report is made**: which declarations and `/sys` operations they write by a name (`Context::reader_writes`) and which representations are closed where they stand (`Context::closed_representation`), so a term is tried as held before anything reduces it.

## Goal

A report states each term as its reader wrote it, or as they could write it. Where a comparison parted beneath what was written, it states the pair the checker parted on and the names it opened to reach it.

## Settled

- **A term is shown as held where its reader can write it.** It can be written where every declaration and `/sys` operation it names is one its reader writes (`Context::reader_writes`) and it holds no literal of a representation closed where they stand (`Context::closed_representation`). Held, it is shown with each redex that unfolds no name contracted — a lambda applied, a match or a projection of a constructor or a literal — by the step the checkers take (`curios_analysis::weak_head`), and each text or character the compiler built as the literal its value is. A term its reader cannot write so is shown evaluated, by `normalize`, as today. One function shows every term of a report: a goal's scope and obligation, a candidate's check and a refusal's sides.
- **The pair is the checker's own.** It is read by asking the refused comparison once more while the report is made, past the table's remembered refusal (`remembered_run`), every solution it makes rolled back, and no hearing listening, so `--judgments` stays the program's. Where the second asking is not refused, no pair is stated.
- **Which pair.** The route from the refused comparison is followed down, outermost first, while no step opens a body — a lambda, `match`, `let` or `rec` the step above did not hold — and of its pairs the deepest is taken whose two sides name no binder the comparison opened and which its reader can write. A pair that prints as the sides do states nothing.
- **The line.** Beneath `inferred` and `expected`, `` `A` and `B` differ ``, then `` , with `X` unfolded `` or `` , with `X`, `Y` and `Z` unfolded ``, naming each definition opened on the way. The pair is printed whole, as the sides are.
- **The sides stay** as they are.
- **The terms elaboration holds.** `List`, `Box` and `Io` are their own weak-head form, their operand reduced where something reads it, so `List(Names())` is held as written. A motive's application stays held and is contracted where it is shown. A monad a missing embedding names is the name as written, `Lift(Counter, Io)`, which no contraction opens.
- **A refusal that is no comparison** states the type as written, and `` , which reduces to `X` `` where the head the refusal read differs from it: `` applied: a term of type `Count()`, which reduces to `Nat` and takes no argument ``, `` projected from: a term of type `Count()`, which reduces to `Nat` ``, `` scrutinee: `Names()`, which reduces to `List(Str)` ``, `` expected: `Names()`, which reduces to `List(Str)` `` and `` wanted: `Show(Hidden())`, which reduces to `Show(Opaque)` ``, in the words of an undischarged bound's `` nothing discharged `X`, which reduces to `Y` ``.
- **The certifier's refusals stay as they are**: they are read about the compiler, and `--judgments` names their pair.

## Stages

4. **A mismatch states its pair.** Check: the report suites of `curios-elab`, `curios-pipeline` and `curios`, each expectation whose fault lies beneath what was written restated with its line, and the README's example with `` `0` and `1` differ ``.
5. **A refusal that is no comparison states what its type reduces to.** Check: a test over a call, a projection, a match on a tuple and on a constructor, a function and a tuple where a type written through an alias stands, and a witness wanted through an alias.

## Verification and retirement

Retired once a mismatch whose fault lies beneath what was written states the pair the checker parted on, and no report shows a reduct where its reader could read the term as written. Each stage's check is held by a test, and [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states the rule in place of a side reduced for display and a type shown as it reduces where its shape is the fault.
