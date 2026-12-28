# A refusal that rests on a definition not known to terminate gives one account of it

**A bug.** A recursion not shown to end stands for itself in every judgment, so a refusal that comes to a stop at one is about that recursion, and says so in one account. Why the recursion is not shown to end it says inside the recursion's own declaration alone, and a refusal in a later one leaves its author to find the call that keeps it from being shown.

**Its next step is a delivery**, stage 5, in the elaborator. No verdict moves. Stage 1 was of the steps to a loop from the proof or the type that reached it, which no refusal lists any longer: a proof or a type may name a loop ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).

## What is wrong today

Seen on 2026-12-28 by `check`, with the compiler built from `9ca62c6072`, over `let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k + 1) end;`, which is not shown to end, `let past(n: Nat) -> Nat => g(n) + 1;`, `let need(n: Nat, @_: Holds(n < 3)) -> Nat => n;`, and `Vect` indexed by its length.

- **A mismatch in a later declaration does not say why.** It says that `g` "is not shown to end, so nothing unfolds it", and not which call keeps it from being shown, which is what its author changes.

## How peers answer it

- **Idris** names the path, in the words of what its check knows: `` mult is not total, possibly not terminating due to recursive path Main.mult -> Main.mult -> Main.mult `` ([Idris 2's source](https://github.com/idris-lang/Idris2/blob/7727b3047a6fdb14df02b8076e0f264301204afd/src/Core/TT.idr#L295)). A mismatch in a type says nothing of it.
- **Agda** names every function its check failed for and lists the calls it could not show to decrease, each at its place ([a thread quoting it](https://lists.chalmers.se/pipermail/agda/2020/012092.html)). A function marked `NON_TERMINATING` does not reduce in a type ([its manual](https://agda.readthedocs.io/en/latest/language/termination-checking.html)), and a mismatch over one shows the two terms alone.
- **Lean** states what it tried and could not show, a reason for each parameter structural recursion was tried on, and the way out, `termination_by` ([its reference](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/#structural-recursion)). Where `decide` stops, it goes down the scrutinees of the stuck match to what stopped it and names that, with a hint by what it is (`blameDecideReductionFailure`, [`ElabTerm.lean`](https://github.com/leanprover/lean4/blob/v4.20.0/src/Lean/Elab/Tactic/ElabTerm.lean#L368)).
- **To adopt:** one account whoever asks; Agda's places, a call a note; Lean's look, made where the judgment stopped; and every peer's wording, the check's failure and never the program's. **To avoid:** a mismatch that shows two terms its reader sees as one, with no word of why.

## The design

- **One look, made where the judgment stopped.** A term is reduced and followed to what it is stuck on: into a call that stands as written because the `match` it opens on is stuck, and where it stops at an operation, through each operand that computes, a type, a function and a bound's proof left out, which stop nothing. A part met twice is read once, so a look costs what the term holds and not its paths. A comparison is looked at along the way it went before it was refused, from the outermost pair: `g(a)` against `g(0)` is refused at `a` and `0`, and stopped at `g`. A bound is looked at in the decision it asks, where it was searched for, so a `let`'s name is read as what it stands for; a missing arm in the scrutinee's indices; a missing witness in the arguments of what was wanted; and any other refusal in the type it states. So nothing is blamed that a judgment did not wait on, and no refusal has a search of its own.
- **One account, said beneath whichever refusal it was.** `` `g` is not shown to end, so nothing unfolds it ``, or `` `past` reaches `g`, which is not shown to end, … `` where what is written does not name it; then why, and a note at each call, as a recursion with no value is told (`undescended_stated`, `undescended_notes`, `curios-elab/src/error/display.rs`). A definition holding a goal takes the same line with its own reason. The headline stays the judgment's own: "read through a member not shown to end" goes, a headline chosen by where the read stands, which [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) rejects of a bound for the same reason.
- **What a value of such a term is, no search says.** Where every value a search found is of a term nothing unfolds, the account stands in the place of the values. Beside another atom's they are kept, as the search's and never as sure. Either way the account comes ahead of the advice.
- **The advice is one that works.** A guard is advised where an arm records it (`records_case_equation`), and where the decision names no local, a function handed the call.
- **One grading says whether and why.** The walk hands back what it found, the verdict is read off it, and so is the circuit where a report asks. Nothing is walked twice, so no search for the reason can run out. The verdict reads what it read, and the certifier's is the function it was.
- **A declaration keeps why with what it concluded.** The graded calls of a recursion not shown to end are held in its declaration's record beside its lints and its settled places, which are placed in the same text, and the circuit is made of them where a report asks: making one closes every path of the calls, which a large recursion should not pay where nothing is refused. A unit compiled after reads the verdict alone and is told no reason, since the calls are written where its reader does not stand.

## Rejected

- **The circuit found again from the published declaration**: what a later declaration reads of another holds no position, so a circuit found there places none of its calls.
- **The circuit kept with the verdict a later unit reads** (`Classified`): a stored unit says what its items mean and not where they were written.
- **A headline for each refusal that stops at such a definition**: one fault then has as many names as places.
- **The step the definition would take, tried to tell whether it would have helped**: nothing unfolds a loop, in a report as in a judgment, and that `g(x)` would stop at `x` as well is no reason to leave out that it stopped at `g`.

## Stages

5. **A later declaration says why.** Check: each mismatch and bound over `g` in a later declaration shows the call that goes round; the same report from a compile over a baseline that keeps `g`, from a record a cabinet held and from a whole compile; a loop of another unit is named with no reason.

## Verification and retirement

The programs above, each beside its control; the suites under `rules/totality*`, `recursion/`, `bounds.rs`, `inference/` and `reports/`; the records' suites of `curios-pipeline` for stage 5. [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states the one account and where it is looked for, [`curios-elab`'s README](../../../curios-elab/README.md) what a declaration's record keeps of a recursion, and [A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md) and `documentation/usage.md` are held to what the refusals now print. This file is then deleted.
