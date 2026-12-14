# A decided fact is an equation, and a primitive asks no proof

**Adopted, and not refined yet.** That a decision holds is stated as an equation, `Eq()(b, true)`, so the types `True`, `False` and `Holds` go and the three names stay as definitions of `/std` over `Eq`; an operation of Curios/Core that has no answer outside a domain takes no proof, its type saying what it answers on each side of its own decision; and a row that does not return takes the type its description yields after its operands. With them the trusted base reads no name of the library to state a bound, and an empty match is what it says it is: a case inversion ruled out. The user adopted it on 2026-12-14.

**Its next step is refinement**: stage 2 tried in a scratch build over three operations, as stage 1 was, with what it refuses of `/std` and what it costs read, and each point under *Open* settled.

## What is wrong today

- **The trusted base reads the library by name to type its own operations.** Nineteen operations of Core state a bound as `Holds` of a decision, built from the name `SyntaxRegistry` gives (`Intrinsic::signature`, `curios-core/src/intrinsic/signature.rs`), and `ByteBelow` answers one. Nothing holds the declaration under that name to what the bound takes it to mean: put with nothing in scope, a module that declares `Holds` true of every decision reads the first element of an empty list of proofs of `False`, and the certifier admits it. A program never meets this, the prelude standing before it and a name being one declaration ([An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md)), so what it costs is what the trusted base rests on: a file of the library, and the registry carried through `curios-core`, `curios-analysis` and `curios-cert` for this name and `Option`'s.
- **One fact has two statements and a bridge.** `Holds(b)` is a match answering `True` or `False`, and `Eq()(b, true)` says the same; `/std/Bool`'s `eq_of_holds` and `holds_of_eq` cross between them, and `false_neq_true` proves by a transport what an empty match on the equation states.
- **The prover reads how `Holds` is written.** It takes a bound's decision off the match `Holds` unfolds to, checks that the arm at `true` is `True`, and restates a bound over a conjunct by replacing that match's head (`decision_of`, `over`, `curios-elab/src/entailment.rs`): readings of a definition's text, which a definition written otherwise does not answer.
- **An empty match on `False` rules nothing out.** `False` declares no constructor, so the match that closes a dead arm states no case and no reason; on `Eq()(false, true)` it is the one case, ruled out at the scrutinee's indices, which is what [Prop is strict, proof-irrelevant and definitionally K](../../design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md) says a match with no arm is.
- **A row that does not return takes a type before operands that cannot name it.** `foreign proc_exit(Byte) -> Never` is typed `(@A: Type, Byte) -> Io(A)`: the type stands in scope of the operands, which a declaration writes as wire types alone.

## What was measured

By probes on standard input at the compiler built from `a663a9223`, and by a scratch build at `bcfc4fdac`.

- **`/std` certifies whole with the three as equations.** With `Eq` declared in `/sys` and `True`, `False` and `Holds` definitions over it, the elaborator's fill writing `Eq/refl()` where a bound's two sides convert with nothing solved, its prover reading a decision as the equation's first index, and its empty matches naming `Eq`, the library's build accepts `/sys`'s 240 items and `/std`'s 3,758 with no line of the trusted crates changed, and of `/std` only `Eq`'s own file and one re-export.
- **An equation does what `Holds` does.** With none of the three: `Eq()(2 < 3, true)` is `Eq/refl()`; under `match a < b | true => …` so is `Eq()(a < b, true)`; a hypothesis `h: Eq()(i < List/length(xs), true)` closes the `false` arm by `match h end`, at data; `Eq()(a <= b, true)` is handed where `Eq()(a + 1 <= b + 1, true)` is asked; a structure that holds one stays at `Type`, and one omitted is filled at `n = 5` and refused at `n = 300`. Refused as they must be: `Eq/refl()` in the arm at `false`, with no guard, and `match h end` in the arm at `true`.
- **A match on an equation between two stuck terms teaches nothing**, as today: after `let refl() = h;` over `h: Eq()(a < b, true)`, `Eq/refl()` is refused at `Eq()(a < b, true)`. [An arm on an equation reads one side for the other](../theory/100-an-arm-on-an-equation-reads-one-side-for-the-other.md) answers it.
- **The function form of `False` is no second statement to use throughout.** From `h: (P: Prop) -> P`, `h(A)` at `A: Type` is refused, a proposition standing where no type is wanted, so a dead arm at data needs a proposition a match takes apart; and a structure that holds a bound so written is raised a level.
- **A read typed by its decision is accepted, and its bound is the library's.** `raw(xs, i)` at `match i < List/length(xs) | true => A | false => (T: Type) -> T end`, and over it `get(xs, i, @ok: Holds(i < List/length(xs))) -> A` written as `match i < List/length(xs) | true => raw(xs, i) | false => match ok end end`, check and run; a record holding a proof of `False` read out of `raw(empty, 0)` is refused, "a proof in `bad` reaches `crash`, which is not known to terminate". The arm at `false` as `(P: Prop) -> P` is refused, the arms of one match standing at one sort.
- **The optimizers keep the test such a `get` makes.** `wonder --stage anf-optm` shows `match scrutinee | true => /sys/List/get(…) | false => unreachable end` in the function as compiled alone.
- **A row with its type last infers it.** `proc_exit(code: Byte, @A: Type) -> Io(A)` called as `proc_exit(4)` in an arm of a match at `Io(Nat)` checks, and the program ends with status 4.

## Settled

By the user on 2026-12-14.

- **The decided part stays.** A fact a decider answers is stated through the decision and discharged by reduction ([A bound is stated in a decided proposition and discharged by reduction](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md)): what a program verified of a value it was handed lifts to a proof by it. What goes is the reflection into two types.
- **`True`, `False` and `Holds` are names of `/std`**, definitions over `Eq`, and no type.
- **It is taken first of the area's adopted work**, so the proofs the specifications after it write are written over an equation once.
- **The trusted base names nothing of the library and recognises nothing by its shape.** A name held to its meaning by a check where it is declared is a second statement of the declaration, and so is a rule that takes any family shaped as `Eq` is.
- **An operation with no answer outside a domain takes no proof.** Its type is a match on its own decision: what it answers where the decision is `true`, and `(T: Type) -> T` where it is `false`, a value of every type being what only a computation that does not return has. `{}` there says a value comes back where the machine stops; a wrapper that tests and answers `{}` is true by how it is written, which no type states.
- **A bound is the library's.** `/std` writes the function that takes one over the operation, the bound closing the arm at `false`.
- **A row that does not return takes its type last**, `(…, @A: Type) -> Io(A)`.

## Open

- **Where an operation is known to return.** Outside its domain it is a term that may not return, which data may be and a proof may not ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)): the certifier is to hold it total exactly where its type has reduced to the arm at `true`, decided where it types the operation, as it notes a group that does not descend. What keeps such an answer out of a proof is the reading [A recursion that does not end answers a type that has a value](../soundness/101-a-recursion-that-does-not-end-answers-a-type-that-has-a-value.md) lists the gaps of, so this rests on that specification and adds no way of its own around it.
- **What stops reducing.** `Byte/to_nat(Byte/of_nat(n, @h))` is `n` today under a hypothesis `h` alone, the narrowing a neutral the widening undoes; over a guard it is a stuck match. Read by stage 2's scratch build: the declarations of `/std` that no longer check, each a lemma to cite or a guard to write.
- **The test a bound makes dead.** A match with an arm that is `unreachable` is its other arm, by a rule of the optimizer over its own terminator; whether in `curios-anf` or `curios-cps`, read off the corpus.
- **`ByteBelow`.** It answers a proof, so it states a proposition: as a transport, handed a family over `Bool` and its value at `true`, it names none.
- **Whether `True/qed()` stays beside `Eq/refl()`**, one proof under two names, 342 times in `/std`.
- **The board's question.** It puts a term at `/std/Bool/False`, a definition then; 37 of its 38 witnesses written in Curios/Core name `True` or `False` as a family and are restated, each held to the refusal it states.
- **`Option` on the wire.** The other name the trusted base reads, for one operand of one row; [the finding](../soundness/000-findings.md) holds it, and with it settled `SyntaxRegistry` leaves the three crates.
- **What an empty match on a bound then rests on.** On `False` it rests on no rule of the unifier, the family declaring no constructor; on `Eq()(false, true)` it rests on the conflict of two literals, a rule [An arm is handed the index equations no variable solves](105-an-arm-is-handed-the-index-equations-no-variable-solves.md) takes out of the trusted base, the elaborator writing the refutation, a transport over a match on `Bool`, at every arm a bound closes. What those terms cost is that specification's to read.

## Weighed against it

- **A check of the declaration where it is declared**, as Lean's kernel holds `Eq` before it admits quotients and Rocq's a registered type's constructors: the trusted base still reads the name, and states the declaration a second time.
- **The bound stated by Core's own function types**, the library crossing to it: a second equality beside `Eq`, which cannot be the one used throughout.
- **An equality of Core's own**: a reserved name, carried through resolution, the registries and every reader of a unit.
- **A default outside the domain**, as Rocq's arrays answer: a value nothing stated ([A partial primitive is totalized by a canonical extension, or it states its domain](../../design/arithmetic/a-partial-primitive-is-totalized-by-a-canonical-extension-or-it-states-its-domain.md)).
- **A definition beside a machine version**, as Lean's arrays and Agda's builtins keep: two statements of one operation.

## Peers

Lean reads a `Bool` where a proposition is wanted as `b = true`, and SSReflect's `is_true` is the same equation behind a coercion; Agda's `T` and Rocq's `Is_true` are the match Curios has today, and Idris's `So` a family indexed by the decision, whose own module advises stating the property instead. Haskell, Lean and Idris type an exit at `IO a` for every `a`.

## Stages

1. **The three are definitions over `Eq`.** `Eq` is declared in `/sys`, where the three stand, and they are definitions over it; the fill writes `Eq/refl()`, the prover reads the equation, and an empty match names `Eq`. `eq_of_holds`, `holds_of_eq` and `false_neq_true` go. Check: `/std`, its tests and the corpus check; each probe under *What was measured* is a test put to both checkers; the certifier's suites and the board's witnesses, restated, are each refused as they state.
2. **An operation with no answer outside a domain takes no proof.** The nineteen are typed by their decisions, a negation the arms exchanged and a conjunction two matches, `/sys` holds each as it is, `/std` writes each function that takes a bound, `ByteBelow` is the transport, the certifier holds an operation total where its type has reduced to the arm at `true`, and the optimizer takes a match with an unreachable arm for its other arm. Check: no trusted crate names `Holds`; each declaration of `/std` that no longer checks is named and argued; the corpus's results and its modules' fuel are read beside the ones before it.
3. **The four names are `/std`'s.** `Eq`, `True`, `False` and `Holds` are declared in `/std`, and `/sys` states no proposition. Check: `/sys` names none of them, and the registry's slots for them name `/std`.
4. **A row that does not return takes its type last.** Check: `/std/Proc/exit` is `proc_exit(code)` as it stands, and each reader of such a row takes the type after its operands.

## Verification and retirement

It retires when the trusted crates read no name of the library to type an operation, `True`, `False` and `Holds` are definitions of `/std`, and each stage's check holds. It restates [A bound is stated in a decided proposition and discharged by reduction](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md), [A partial primitive is totalized by a canonical extension, or it states its domain](../../design/arithmetic/a-partial-primitive-is-totalized-by-a-canonical-extension-or-it-states-its-domain.md), [Equality is decided where a decider exists and is `Eq` everywhere, joined by one law](../../design/theory/equality-is-decided-where-a-decider-exists-and-is-eq-everywhere-joined-by-one-law.md), [Effects are descriptions and the carrier has no eliminator](../../design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md), [The soundness board](../../design/soundness/the-soundness-board.md) and the syntax reference's paragraph on `Never`.
