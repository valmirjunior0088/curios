# Two calls of one head are compared at each step of unfolding

**Not refined yet.** An incompleteness: a lemma whose sides are implicit is refused a proof whose operands a rewrite rule changes before they are compared, where the call written out is accepted. Conversion compares two calls of one definition by their spines only as the problem first spells them, and otherwise reduces both sides whole, so a call met on the way down — a method read off a witness, the definition it names, an intrinsic before its rules rewrite it — is never compared as the call it is. This specification has conversion unfold a step at a time, comparing two calls of one head at each step under the rule two calls of one definition follow today.

**Its next step is refinement**: the questions under *Open*. [The ring's equations and the theory leave the trusted base](103-the-rings-equations-and-the-theory-leave-the-trusted-base.md) reads `==`'s operands by this rule at its first stage, so this lands before that stage.

## What is wrong today

- **A lemma whose sides are implicit is refused a proof of `x < 64`.** Seen at `f5a315b8f`, over `let f(@a: Nat, @b: Nat, p: Holds(a < b)) -> Nat => a;`: where `p: Holds(x < 64)`, `f(p)` is refused, "undecided conversion", between `Holds(x < 64)` and `Holds(? < 63)`, "never solved: the implicit argument `a` of `f`"; `Holds(x < y + 1)` is refused the same way, against `Holds(? < y)`, and so is a lemma with one side implicit, `one(x, p)` over `(a: Nat, @b: Nat, p: Holds(a < b))`, against `Holds(x < ?)`. Accepted beside them: `p: Holds(x < y)`, the call written out, `f(@x, @64, p)`, and the first at `Int`, where no rule takes a successor off both sides.
- **The pair as written is three steps above the comparison that decides it.** `x < 64` is elaborated as a call of `Cmp(Nat)`'s witness method, `W.0(x, 64)`; forced, the method is `Nat/lt`, whose body is the intrinsic `Nat/le(x + 1, 64)`, which reduction rewrites by the comparison's rule at two successors to `x <= 63` in the step that reaches it. Two calls of one definition are compared by their spines on the raw spelling alone (`compare_same_global_apply`, `curios-elab/src/convert.rs`), and a method read off a witness is no head it identifies, so the pair is reduced whole.
- **The reduced comparison keeps a guess.** `x <= 63` against `?a + 1 <= ?b`, operand by operand (`convert_stuck_intrinsic`), solves `?b := 63` while `x` against `?a + 1` is undecided, and the pair waits with what the run solved standing, before any term holds its spines. Held later, `?a + 1 <= 63` is `?a <= 62`, which `x <= 63` never meets.
- **The certifier forces a method of a witness.** "A field read off a global is no call of a definition: it is forced, the global unfolding to its value… so a method of a witness that takes no parameter, `Add`'s at `Nat` among them, costs no spine comparison before it is forced" (`one_definition_by_its_spines`, `curios-cert/src/certifier/convert.rs`). The elaborator's rule states that the certifier compares the same pair the same way, so a step the elaborator compares is one the certifier compares too, or the two read one pair two ways.

## Settled

- **Two calls of one head are compared where they meet, at each step** (decided by the user on 2026-12-16). Conversion unfolds a step at a time, and where both sides are calls of one head — a definition, a method read off one witness, an intrinsic before its rules — their arguments are compared under the rule two calls of one definition follow today: agreement with nothing solved decides the pair, agreement that solves a metavariable is a choice the pair's term takes where it holds the spines ([`Context::holding_spines`](../../../curios-elab/src/context/parked.rs)), and a mismatch decides nothing, the next step being taken.
- **An intrinsic's operands follow the same rule.** Two applications of one intrinsic are compared operand by operand before its rules rewrite them, and an operand pair solved while another waits is a choice, not a solution kept.

## Open

- **Which side unfolds first.** Lean unfolds the side whose definition stands higher, by a definitional height; the order a module's items are put in once (`curios_core::Definitions::ordered`) may serve as the height.
- **What the certifier compares.** Its rule forces a method read off a witness for what a spine comparison costs: whether it compares at each step as the elaborator does, or keeps forcing and the elaborator's sentence on the two comparing alike is restated, and which pairs the two then read apart, counted over `/std`.
- **What it costs.** A spine comparison at each step is work where a mismatch is the common answer: read over the elaboration and certification of `/std`, and against the fixtures of `curios`'s `tests::runaways`, which state the budget each program that grows answers inside.
- **Where today's rules stand.** `compare_same_global_apply` on the raw spelling and `compare_same_rec_apply` are this rule at one step: whether they become its first step or stay beside it.

## Weighed against it

- **A rule at the raw spelling for one method of one witness**, both heads unfolded while they are that method and compared where a definition or an intrinsic appears: a commit or two, and a partial copy of the walk this specification makes, standing in front of the reduction it would leave as it is.
- **Putting the successor back** on both operands of the side that has none, `x + 1 <= 64`, where the other is a successor over an unsolved variable: a rule for successors alone, beside the one calls already follow.

## Peers

Lean 4's `isDefEq` unfolds lazily, one side at a time by definitional height (`lazyDeltaReduction`, `Meta/ExprDefEq.lean`), and where both sides reach one constant tries their arguments first (`tryHeuristic`, from `unfoldBothDefEq`), its `Nat`'s `<` being a definition. Rocq's unifier, `evarconv`, tries the arguments of two applications of one head before it unfolds either.

## Stages

Not refined yet; as known:

1. **The elaborator compares at each step**, intrinsic operands included, under the rule above. Check: the three calls above accepted at `Nat` and at `Int`, the controls as they stand, `curios-elab`'s and `curios`'s suites, `/std` checked with each verdict that moves named and argued, and the runaway fixtures within their budgets.
2. **The certifier's comparison**, as *Open* settles it, with `curios-cert`'s suites and the two checkers' agreement over `/std`.

Retired when both stages have landed and the calls above are tests.
