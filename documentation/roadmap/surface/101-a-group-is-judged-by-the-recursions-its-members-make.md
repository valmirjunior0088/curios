# A group is judged by the recursions its members make

**A bug.** `and` says which bindings can name which and nothing more, as the user decided on 2026-12-13: whether a recursion ends, which members share universe levels and which members are recursive bindings at all follow from who names whom, which the compiler finds. Three places still judge a group by what `and` wrote. The top level refuses a group whose members fall into parts, where a block takes the same group apart. A local group holds every member to a recursive binding's rules before its recursions are found, and words each refusal as a mention that is not there. And the lint of an unused `let` counts a binding's mention of itself as a use. Beneath them, the elaborator finds a group's parts by a search of its own beside the one every other stage calls.

**Its next step is a decision**: the first point under *Open*, which stage 1 rests on; the second settles stage 2.

## What is wrong today

Each case was seen with the compiler built from `main` on 2026-12-16.

- **A local group holds a member nothing names to a recursive binding's rules.** In a block, `let a = 1 and c: Nat = 3;` is refused, "`a` mentions itself and states no type". `let (a, b) = (1, 2) and c: Nat = 3;` is refused, "a recursive binding is a plain name". `let a: Nat = Io/pure(1)! and b: Nat = 3;` is refused, "`a` is bound by an action that mentions it". No value in any of the three names a member. Control: `a` and `c` written as two `let`s are accepted. Once a group has two members, or its one member is mentioned, `lower_let_group` (`curios-module/src/into_core/lowerer.rs`) holds every member to the three rules, a name, a stated type and no `!`, before `recursions` finds which members make a recursion, and words each as broken by a mention. `documentation/language.md`'s Recursive groups states the rules of every member, a sentence beside the one that says a member no other reaches "is the binding it would be in a `let` of its own".
- **A top-level group that is no cycle is refused.** At the top level, `pub let f(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => f(m) end and g(n: Nat) -> Nat => f(n) + 1;` is refused, "needless group", "declare each part on its own: `f` alone and `g` alone". A group of types is refused the same way: `Tree` over a `Leaf` that never names it. Control: the same `f` and `g` as a group in a block compile. `elaborate_module_rec` (`curios-elab/src/elaborate/module.rs`) elaborates the group, finds its parts and refuses (`Error::GroupApart`), an item being elaborated into one item. [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) states the refusal, "A top-level group is a cycle and nothing else", for what a needless member would be held to: the group's universe levels and its descent. Taking the group apart holds it to neither, and the user revoked the decision's rejection of that on 2026-12-13.
- **A local recursion nothing outside it reads raises no lint.** In `pub let f(n: Nat) -> Nat => let go(k: Nat) -> Nat => match k | 0 => 0 | m + 1 => go(m) end; n;` nothing reads `go`, and `curios check` reports nothing. The same holds of an `even` and an `odd` that call only each other, and of `let d: Nat = d;`. Control: with `go`'s call of itself taken out, `go` is an `unused let`. The lowering takes a binder as used wherever a written name resolves to it (`used`, `curios-module/src/into_core/lowerer.rs`), the recursion's own body among them, and the lint reports only what the lowering found unread (`binder_lints`, `curios-elab/src/lints.rs`). At the top level a function only it calls is an unused declaration, since `unused_declarations` walks from the roots.
- **Two searches find which members reach which.** The lowering finds a local group's recursions by `strongly_connected` (`curios-common`), whose module states it is "the one search every stage that asks which nodes reach each other calls". The elaborator finds a top-level group's parts and a nominal group's by `cycles` (`curios-elab/src/elaborate/module.rs`), a search of its own that gathers the whole reach of each member.
- **A declaration's place is answered under two names.** Read in the code: `Declarations::item` and `declaration` (`curios-core/src/declarations.rs`) have one body, the place of the item declaring a name, and `items` answers a list of the one place it is asked of. A declaration holds several items again once stage 2 takes a needless group apart, which may make a declaration's place and its item's two answers again.

## How peers answer it

- **Haskell** types the bindings of a group by its declaration groups, each a minimal set of mutually dependent bindings, in the order they depend on one another ([the Haskell 98 Report, §4.5.1](https://www.haskell.org/onlinereport/decls.html)), so a binding is generalized over what it alone needs, as a part here closes its own universe levels.
- **Lean 4** takes a `mutual` block apart into its strongly connected components before it decides how each recurses, so a definition the others do not reach is checked as one written alone ([Zulip](https://leanprover-community.github.io/archive/stream/270676-lean4/topic/How.20to.20know.20if.20a.20function.20is.20recursive.3F.html)).
- **OCaml** accepts a `let rec` that is no recursion and warns, warning 39, "unused rec flag" ([`ocamlc`'s warnings](https://ocaml.org/manual/comp.html)).

In each, a group written wider than its recursions means what its recursions mean, and the width is worth a lint at most.

## Settled

- `and` says which bindings can name which and nothing more, and the decision's rejection of splitting a top-level group that is no cycle is revoked (2026-12-13).
- A member of a local group no member names is the `let` it would be written alone: it may leave its type out, be a pattern, or perform `!` (2026-12-15).

## The design

- **One search.** Every group's parts are found by `strongly_connected`, a part after every part it reaches, which is the order they elaborate in. `cycles` goes. Where the lint names the parts, it names them in the order their first members are written.
- **A local group.** The members of a recursion alone are held to a recursive binding's rules, each refusal naming the mention it is about; the rest lower as `let`s, in the order their naming allows. The attempt of 2026-12-15 on the branch `housekeeping/local-groups` (`f4fcdc7ff`) does this, `language.md`'s sentence restated with it, and leaves the first point under *Open*.
- **A top-level group.** A group found to fall into parts is elaborated again, each part as an item of its own, after the parts it reads, for definitions and for types alike. Closing each part's levels where it stands is not enough: the members of a group are elaborated at one instance, so `keep((A: Type, x: A) -> A, keep)(Nat, n)` beside a needless `and let keep(A: Type, x: A) -> A => x` would still ask a level to be below itself, where the two written alone compile. The demand that elaborates a unit's items already undoes an attempt and makes it again (`curios-elab/src/elaborate/module/demand.rs`), so the second elaboration is a needless group's alone. A declaration then holds an item for each part, which compilation's entry on `Declarations::item` and `declaration` waits on.
- **The lint.** The lowering counts a use of a recursion's member only where a name outside the recursion reads it, so a recursion nothing outside it reads is an unused `let`, a lone binding that reads only itself among them.

## Open

1. **The order of a local group's actions** (stage 1). A member that performs `!` and is named by one written before it is computed ahead of every member between, so two actions neither of which names the other may run against the order written: `let a: Nat = c + 1 and _b: {} = print("b")! and c: Nat = Io/bind(print("c"), (_) => Io/pure(1))!;` prints `c` before `b`. Recommended: such a group refused, naming the member computed ahead of its place, so that every accepted group runs its actions where their members stand, a refusal being relaxed later more easily than an order once stated is changed. The other ways: the order the naming allows stated in `documentation/language.md`; or the members ordered by another rule.
2. **Where a part's item lives** (stage 2): whether the parts are items of the written declaration, the place `Declarations::items` already answers a list for, or declarations of their own, which a recompile over a baseline then compares one by one.

## Stage 1: a local group holds only its recursions to a recursive binding's rules

The lowering finds the recursions first and holds their members alone to the three rules, as **The design** states, with the first point under *Open* as decided. `documentation/language.md`'s Recursive groups states the rules of a recursion's members.

**Check.** The three programs of the first case accepted, and each refused where its members name one another. The program under *Open* refused or run as decided.

## Stage 2: a top-level group is taken apart

A group found to fall into parts is elaborated again part by part, definitions and types, by `strongly_connected`; `cycles` and `Error::GroupApart` go, and a lint names the parts. The decision's rule and its paragraph "A top-level group is a cycle and nothing else", and `documentation/language.md`'s Recursive groups, are restated.

**Check.** A group and its parts written alone elaborate to the same items, one whose later part uses an earlier one at two levels among them, and a group of types alike. The lint is reported. `/std` is unchanged. `curios-pipeline`'s `tests::order` and `tests::incremental_*` pass, an edit to one part recompiling the parts that read it.

## Stage 3: a recursion nothing outside it reads is an unused `let`

The lint reads the recursions stage 1 finds, as **The design** states.

**Check.** The three programs of the third case each told `unused let`; a local recursion called from outside stays quiet.

## Stage 4: a declaration's place is asked by one method

Where stage 2 leaves `item` and `declaration` answering alike, one method answers a declaration's place and its callers ask it; where stage 2 makes them answer apart, both stay. `items` stays.

**Check.** `curios-core`'s suite and the incremental suites of `curios-elab` and `curios-pipeline` pass.

## Verification and retirement

The suites of `curios-core`, `curios-module`, `curios-elab`, `curios-pipeline` and `curios` pass, and `/std` elaborates as it does. The surface entry on a value that names itself outside a lambda stays an entry: its cause is where the evaluation cycle is refused, which no stage moves, and its second way is stage 3's lint. When stage 4 lands, this file is deleted in its commit.
