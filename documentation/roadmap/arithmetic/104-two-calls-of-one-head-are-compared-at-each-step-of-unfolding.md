# Two calls of one head are compared at each step of unfolding

**A lemma whose sides are implicit is refused a proof whose operands a rewrite rule changes before they are compared, where the call written out is accepted.** Conversion compares two calls of one definition by their spines only as the problem first spells them, and otherwise reduces both sides whole, so a call met on the way down — a method read off a witness, the definition it names, an intrinsic before its rules rewrite it — is never compared as the call it is. The elaborator unfolds such a pair a step at a time where a metavariable is unsolved in it, compares two calls of one head at each step to learn what the metavariable is, and then decides the pair as it decides any other. The certifier, which meets no metavariable, does not change.

**Its next step is refinement**: the points under *Open*, none of them the user's but where one changes what is accepted. [The ring's equations and the theory leave the trusted base](103-the-rings-equations-and-the-theory-leave-the-trusted-base.md) reads `==`'s operands by this rule at its first stage, so this lands before that stage.

## What is wrong today

- **A lemma whose sides are implicit is refused a proof of `x < 64`.** Seen at `f5a315b8f`, over `let f(@a: Nat, @b: Nat, p: Holds(a < b)) -> Nat => a;`: where `p: Holds(x < 64)`, `f(p)` is refused, "undecided conversion", between `Holds(x < 64)` and `Holds(? < 63)`, "never solved: the implicit argument `a` of `f`"; `Holds(x < y + 1)` is refused the same way, against `Holds(? < y)`, and so is a lemma with one side implicit, `one(x, p)` over `(a: Nat, @b: Nat, p: Holds(a < b))`, against `Holds(x < ?)`. Accepted beside them: `p: Holds(x < y)`, the call written out, `f(@x, @64, p)`, and the first at `Int`, where no rule takes a successor off both sides.
- **The pair as written is three steps above the comparison that decides it.** `x < 64` is elaborated as a call of `Cmp(Nat)`'s witness method, `W.0(x, 64)`; forced, the method is `Nat/lt`, whose body is the intrinsic `Nat/le(x + 1, 64)`, which reduction rewrites by the comparison's rule at two successors to `x <= 63` in the step that reaches it. Two calls of one definition are compared by their spines on the raw spelling alone (`compare_same_global_apply`, `curios-elab/src/convert.rs`), and a method read off a witness is no head it identifies, so the pair is reduced whole.
- **The reduced comparison keeps a guess.** `x <= 63` against `?a + 1 <= ?b`, operand by operand (`convert_stuck_intrinsic`), solves `?b := 63` while `x` against `?a + 1` is undecided, and the pair waits with what the run solved standing, before any term holds its spines. Held later, `?a + 1 <= 63` is `?a <= 62`, which `x <= 63` never meets.

## The design

Decided by the user on 2026-12-22, in the place of a comparison that decides the pair at each step in both checkers (2026-12-16).

- **A step's comparison proposes and never decides.** Where an unsolved metavariable stands in a pair, the two sides are unfolded a step at a time, and where both are calls of one head — a definition, a method read off one witness, an intrinsic before its rules rewrite it — their arguments are compared. Agreement answers what the metavariables would be, a choice the pair's term takes where it holds the spines ([`Context::holding_spines`](../../../curios-elab/src/context/parked.rs)), and a mismatch answers nothing, the next step being taken. With the choice taken the pair is asked again, and the ordinary comparison decides it.
- **An intrinsic's operands follow the same rule.** An operand pair solved while another waits is part of that choice, not a solution kept.
- **A pair with nothing unsolved is compared as today**, and pays nothing.
- **So the rule brings no difference of its own between the two checkers.** A comparison that decided would accept two calls because their arguments convert, where the certifier unfolds both and compares what is left; it would then be owed that every reduction keeps what the arguments had, and the certifier has refused, alone, programs the elaborator accepted by its spines. What the elaborator accepts here it accepts by the comparison it makes of any pair, once the metavariables are gone.
- **What the certifier would miss, the elaborator writes.** Where the arguments of two calls convert and what the calls reduce to does not, the step is a proof the language already has: `Eq/subst` over the call as a function of the argument, along `Eq/refl()` at the argument's type. No pair of this specification needs it, so nothing writes one, and a program that does is a finding with that as its fix, not a rule of the certifier's. A method applied to two proofs of one proposition was asked for in fifteen shapes on 2026-12-22, under a lambda, in a list, as a scrutinee, as an operand, under a projection, curried, and in an arm, a function or a tuple a stuck `match` holds, the proofs variables, constructors, functions and `Prop` structs: both checkers accept each. The controls, the three stuck `match` shapes over two numbers, are refused by the elaborator, so the certifier was not asked of them.

## Open

- **Which side unfolds first.** Recommended: the one whose definition stands higher, its height one more than the highest its body names, a fact of the definition alone. The order a module's items are put in (`curios_core::Definitions::ordered`) would let an answer move when a declaration moves.
- **What it costs.** A comparison at each step is work where a mismatch is the common answer, on the pairs that hold a metavariable: read over the elaboration of `/std`, and against the fixtures of `curios`'s `tests::runaways`, which state the budget each program that grows answers inside.
- **Where today's rules stand.** On the raw spelling `compare_same_global_apply` and `compare_same_rec_apply` decide a pair whose spines agree with nothing solved, as the certifier's own rule for two calls does. That stays; whether the part of them that solves becomes this rule's first step is open.

## Weighed against it

- **A step's comparison that decides the pair**, in the elaborator alone: a pair accepted by its arguments is one the certifier has to find again from what they reduce to, and each reduction that loses something is a program one checker refuses and the other does not. It would save the ordinary comparison where the arguments agree, which nothing asks for.
- **The same comparison in the certifier**, so that the two read a pair alike: the certifier meets no metavariable, which is all the comparison is for, and the rule would be trusted.
- **A rule at the raw spelling for one method of one witness**, both heads unfolded while they are that method and compared where a definition or an intrinsic appears: a commit or two, and a partial copy of the walk this specification makes, standing in front of the reduction it would leave as it is.
- **Putting the successor back** on both operands of the side that has none, `x + 1 <= 64`, where the other is a successor over an unsolved variable: a rule for successors alone, beside the one calls already follow.

## Peers

Lean 4's `isDefEq` unfolds lazily, one side at a time by definitional height (`lazyDeltaReduction`, `Meta/ExprDefEq.lean`), and where both sides reach one constant tries their arguments first (`tryHeuristic`, from `unfoldBothDefEq`), its `Nat`'s `<` being a definition. Rocq's unifier, `evarconv`, tries the arguments of two applications of one head before it unfolds either.

## Stages

1. **The elaborator learns from each step**, intrinsic operands included, under the design above. Check: the three calls above accepted at `Nat` and at `Int`, the controls as they stand, the same module with its declarations reordered judged alike, `curios-elab`'s and `curios`'s suites, `/std` elaborated and certified with each verdict that moves named and argued, and the runaway fixtures within their budgets. The sentence of `compare_same_global_apply` that the certifier compares the same pair the same way is held to what `one_definition_by_its_spines` does with a method read off a global, which it forces.

Retired when the stage has landed and the calls above are tests.
