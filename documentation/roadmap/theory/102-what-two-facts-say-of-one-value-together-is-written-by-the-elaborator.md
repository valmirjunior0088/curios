# What two facts say of one value together is written by the elaborator

An arm can hold two facts about one value, a guard around it and its own case, or two matches on two spellings of it, and nothing says what the two say together: the parts of the two values are not held one, and what an arm that never runs holds decides what the arm that does run may say. So a correct program is refused, at a type that differs or a bound that is undischarged. Nothing false is accepted, and nobody is known to have met it outside our own probes. In its place both checkers hold a rule of order, that of two names for one value the later stands, which answers the values built from the names and not the names. **Not refined yet.** The next step is a bounded investigation.

## What is wrong today

Each was seen on 2026-12-28 by `check`, with the compiler built from `535636bd0b`, over:

```text
let wrap(n: Nat) -> Option(Nat) => Option/some(n);
let again(n: Nat) -> Option(Nat) => Option/some(n);
let same(n: Nat) -> Nat => n;
let rebuild(o: Option(Nat)) -> Option(Nat) =>
    match o | some(x) => Option/some(x) | none() => Option/none() end;
let told(b: Bool, @_: Holds(b)) -> Nat => 1;
```

**Two matches on two spellings of one value give it two names, and nothing holds the names one.**

```text
let f(n: Nat) -> Nat =>
    match wrap(n) | none() => 0 | some(w) =>
        match again(n) | none() => 0 | some(u) => let _: Eq()(w, u) = Eq/refl(); 1 end
    end;
```

is refused, "`w` and `u` differ". `Eq()(Option/some(w), Option/some(u))` in its place is accepted, by the rule of order, and `Eq()(w, u)` is accepted once both `none()` arms are left out, each match then being its arm at `n`. Control: `Eq()(w, u + 1)` is refused in every form. By `prove()` the claim is refused as well, which is an [entry](000-findings.md) of its own, since its fix is one step of the prover's.

**A guard, and a match inside it on what the guard holds.** For `g: (Nat) -> Option(Nat)`, under `match rebuild(g(n)) | some(u)` and then `match g(n) | some(w)`, `Eq()(w, u)` is refused, and so it is with the two matches exchanged. Nothing written in the inner arm meets the two values as they stand: the outer guard answers its own spelling first, so `let e: Eq()(rebuild(g(n)), Option/some(u)) = Eq/refl();` stated ahead of the inner match and matched in its arm, `match e | refl() => … end`, teaches nothing. Stated with a local handed back, `rebuild(g(same(n)))`, the same match makes `w` and `u` one, in both checkers: that is the term this specification has the elaborator write. Control: `Eq()(w, u + 1)` beneath it is refused.

**What an arm said of a term is no fact where a match inside it says more of that term.** `match g(n) | 6 => match g(n) | 0 => 0 | w + 1 => told(w == 5) end | _ => 0 end`, for `g: (Nat) -> Nat`, is refused, "undischarged bound", "it fails at `w = 6`", though `w + 1` is `6`. Controls: `told(g(n) == 6)` with no inner match is accepted, and so is the program with the outer fact named before the inner match, `let six: Holds(g(n) == 6) = True/qed();`. One spelling is answered by one equation, the innermost, so the outer fact checks by no reflexivity where the bound stands, and a bound asked again with its arms' facts as hypotheses is handed the inner alone (`in_force`, `curios-elab/src/entailment/hypotheses.rs`). So is `let _: Eq()(f(m), u + 1) = prove();` refused under `match f(n) | u + 1`, `match f(m) | v + 1` and `match e | refl()` for `e: Eq()(n, m)`, where the last makes the two calls one.

**An arm that never runs, once written, decides what the arm that runs may say.** `let h(n: Nat) -> Nat => match wrap(n) | none() => 0 | some(y) => let _: Eq()(y, n) = Eq/refl(); y end;` is refused, "`y` and `n` differ", and accepted with `| none() => 0` left out. With its `none()` arm written, the `g` of [A second match keeps names of its own](101-a-second-match-keeps-names-of-its-own.md) "is not shown to end, so nothing unfolds it", and `let _: Eq()(g(3), 3) = Eq/refl();` is refused, and accepted with the arm left out. What a scrutinee computes to is asked only where an arm is left out (`known`, `curios-elab/src/elaborate/match_.rs`).

**Uncertain: the rule of order may be passed over in the elaborator where a case's value still holds an open hole, and applied too far while an equation is settled again.** By reading, and no program is known. `names_a_value` (`curios-analysis/src/case_equation.rs`) compares the form with each value by its spelling, and the elaborator hands it values with the holes already solved put in and no others (`Filtered::new`, `curios-elab/src/reduce.rs`). A case whose value still holds an open hole, a hidden type argument for one, is not the form yet, so the form is put to the earlier equations as well, and an answer one of them gives returns before `note_declined`, which a miss alone reaches. The certifier, whose terms are ground, applies the rule where the elaborator did not: at worst a refusal by one of the two. Nor does `names_a_value` read the equation a view withholds alone, which `first_not_an_arms_own` is handed: while an equation is settled again, a binder it named first counts as one a later arm opened, and that arm's case is kept from the equations recorded before it, which can only refuse. What retires the rule retires both doubts, and a program that shows either is the first test of whoever takes this.

## Context

- **Conversion rewrites a term to its case, through computation and the other facts in view, and concludes nothing from two values being one.** An equation answers the terms conversion holds equal to its scrutinee and nothing else ([A term is one where conversion says so](../../design/arithmetic/a-term-is-one-where-conversion-says-so.md), [Case equations and their key](../../design/soundness/case-equations-and-their-key.md)); what follows from two of them is hypotheses in conversion, which both decisions reject, as they reject a congruence closure over an arm's equations.
- **The rule of order** (`names_a_value`; "Of two names for one value the later stands" in [Case equations and their key](../../design/soundness/case-equations-and-their-key.md)) puts a case that names a binder its own arm opened to the equations recorded after its own alone. It makes the values built from two names one and leaves the names two. It is also what leaves the two values standing apart for the match on `e` above: without it the filter puts `Option/some(w)` to the outer guard, which answers `Option/some(u)`, and the match reads two sides that are one already.
- **A reduced spelling that is a value answers once** (the same decision, "An answer a reduced spelling gave is final"), for three things: a fact and a computation that meet at a value, `wrap(n)` being `Option/some(n)` inside `some(w)`; two values whose parts no inversion solves, `Option/some(f(j))` and `Option/some(k + 1)`; and the end of a run between forms that are no values.
- **`read_case`** (`curios-elab/src/elaborate/match_.rs`) says what a scrutinee is known to be, by reading; `known` reduces it besides where an arm is left out.
- **The bound prover** (`from_hypotheses`, `curios-elab/src/entailment/hypotheses.rs`; `rewritten` and `Stated::refuting`, `curios-elab/src/entailment/rewriting.rs`) asks a refused bound again in a function of the facts of its arms, where no equation is in force, rewrites each fact by the others and refutes two values of two constructors. It takes two values of one constructor apart nowhere.
- **`unnamed` and `unreached`** (`curios-elab/src/elaborate/matrix.rs`) write the arm of a case the facts refute, and a guard that rules a left-out arm out is read with each local handed back by a function (`handed_back`, `curios-elab/src/typing.rs`), so that it computes where its own equation would answer it first.
- **The unifier** (`invert_indices`, `curios-analysis/src/invert.rs`) solves a match on a proof of `Eq()(c(a), c(b))` by injectivity, and refuses its arm by conflict or by a cycle.

## Goal

Where two facts in force say two things of one value, a program that needs them together is accepted, with an arm that never runs written or left out alike. The certifier takes no rule for it, and both checkers lose the rule of order. No program accepted without the step is elaborated otherwise or checked at a greater cost.

## Settled

- **What two values being one says of their parts is a proof the elaborator writes**: an inversion where a part can be solved, a transport where it stands. The certifier meets a match on a proof and an application, and has no rule of it.
- **It is asked at a refusal that would be reported**, a type that differs, an arm that is missing, a bound that is undischarged, and never inside an attempt elaboration takes back. So a program accepted without the step is not touched. It needs the two checkers to refuse alike, which the one order the equations are asked in gives: a refusal that is the certifier's alone is one the elaborator never asks at.
- **A fact is stated where a proof uses it and nowhere else**, with its locals handed back so that its own guard does not answer it first.
- **Whose names stand is [A second match keeps names of its own](101-a-second-match-keeps-names-of-its-own.md)'s to say**: a variable's match keeps its names, which are below it, and a call's takes the parts. This specification adds no rule of names.
- **One engine.** The proof is the bound prover's, which gains the step it lacks: two values of one constructor are taken apart as two of different ones are refuted. That step is the fix of the [entry](000-findings.md) on what two matches say of one value, and is taken first.

## Open

- **Whether a claim written `Eq/refl()` is asked again.** A type that differs at a `refl` is a refusal like another, and the term written would be the `refl` beneath a match on the proof. `prove()` is how a claim that rests on facts is written, and a `refl` that holds by them alone may be better refused with that said. Recommended: asked again nowhere a reader wrote the proof, the report naming `prove()`.
- **What a reduced spelling that is a value still answers once the step stands.** Of the three things above the first is given back by an inversion, the second is not, and the third stays. A build that puts no value to a reduced spelling (`EquationRun::reduced`, `curios-analysis/src/weak_head.rs`), with `/std` and the suites run on it, says how much rests on each.
- **Which guards a match keeps a name for.** A guard that holds the scrutinee as written is found by reading; one that meets it only once a definition is unfolded is not, the test [Case equations and their key](../../design/soundness/case-equations-and-their-key.md) rejects for a settlement.
- **What the step may spend.** The bound prover's allowance is a tenth of the declaration's budget, shared; whether the step draws on the same one.

## What was tried

On 2026-12-27 the step was written at every match: each match stated what was known of its scrutinee and of each guard that holds it, and each arm searched those statements for parts to make one. It accepted every program above with its controls refused, and it broke programs that are accepted without it: some by time, the search growing with the cube of a nest's depth after two mends and faster before them; one whose match was written away where [A second match keeps names of its own](101-a-second-match-keeps-names-of-its-own.md) keeps it, `match same(n) | 3 => match same(n) | 0 => … | j + 1 => … f(j) … end`, the recursion losing its descent; and one whose names were solved in another order than its arm's index equations need. A step taken at every match cannot keep the goal's last sentence, which is why it is asked at a refusal.

## What it does not reach

- **A type that must compute before a match on it is typed**, `match mk(k < 9)` under `match n / 2 < 10` and `match n / 2 | k + 1`. No proof makes a type compute; conversion answers it, with the filter that follows what an arm brings in.
- **A form whose part another fact answers**, which the filter in front of the equations still passes over: [An arm's fact is spelled once and found by its form](../soundness/205-an-arms-fact-is-spelled-once-and-found-by-its-form.md) takes the filter away.

## The investigation

Does the step, asked only at a reported refusal and stating a fact only where a proof uses it, accept the programs above with their controls refused, while `/std`, `programs/` and the suites elaborate term for term as they do without it? It ends with the stages drawn, or with a program above named for which a reported refusal comes too late.

## What it stands on

[A second match keeps names of its own](101-a-second-match-keeps-names-of-its-own.md), for whose names stand and for the function form its stages write.

## Retirement

"Of two names for one value the later stands" leaves [Case equations and their key](../../design/soundness/case-equations-and-their-key.md), `names_a_value` leaves `could_answer`, and `two_names_for_one_value_are_one_with_every_spelling_of_it` (`curios/src/tests/matching/refinement.rs`) is restated to the names themselves. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) states what a match on a term known by two facts is, and this file is deleted.
