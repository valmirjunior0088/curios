# An action says how it may fail and what it answers, and nothing of where it runs

**Adopted by the user on 2026-12-25, and one stage is left, not refined yet.** An `Io(A)` cannot fail and a `Try(E, A)` fails with an `E`. A test is a third kind of action beside them: an inductive of three cases, with a sequencing, a scope and a running of its own. Written over `Try`, it leaves `/std` one sequencing of what may fail, and what a check found is a failure as any other is.

**Its next step is the user's answer** to the question under *Open*, which the form adopted does not settle: built as adopted, it lets the order of two lines decide whether a test is accepted.

## What is missing today

- **`Test` does by itself what `Try` does already.** `Test(A)` (`curios-prelude-build/std/Test.crs`) is a success, a list of failed checks, or an `Io` of another test. `bind`, `step`, `gathered` and `finish` each walk the three cases, and `scope` runs its body to its end to hand a failure past the scope. The module is 113 lines, comments aside, and 66 where `Test` is a name for a `Try`.
- **No type unfolds a test's sequencing**, its recursion on an `Io` not descending ([Sequencing and embedding state their laws](300-sequencing-and-embedding-state-their-laws.md)).

## What is known

**`Test(A)` as a name, `Try(Test/Failures, A)`, was built on 2026-12-25 over the stage before it, and was not landed.** `/std` checked whole with it. Two programs show what it brings, each run with that compiler.

A scope in a test takes its failure from its first step:

```crs
test opened_first =>
    let n =
        Try/scope((s) =>
            let f = File/open(s, Path/of_str("/dev/null"), Mode/read())!;
            let () = Test/assert("it opens", true)!;
            Try/pure(1))!;
    Test/equal(n, 1);
```

- It is refused, "no witness", a `Monad/Lift` wanted from `Test` into `(x0) => Try(Io/Error, x0)`: the scope is an action elaborated by itself, whose failure is open until `File/open` settles it.
- Controls: with the two steps swapped it is accepted and passes, and so it is as written with `Try/scope(@Test/Failures, ..)`.

An embedding written out settles an open failure to a test's:

```crs
let act() -> Try(Io/Error, {}) => Monad/lift(print("ran"));
Try/scope((_) => Monad/lift(act()))
```

- A program with no test in it is told that it closes with a description of one, "wanted: `/std/Show(/std/Test/Failures)`". Bound by `let r = Try/run(..)!`, the same scope is accepted, and `r` is a `Result(Test/Failures, {})`.
- Control: `Try/scope((_) => act())` runs.

**Both come from an edge between two types of one head.** The edge that carries a `Try` whose failure can be shown into a test joins a `Try` to a `Try`, and no other edge of `/std` does. In the first program the region's failure is settled by unification before the edge is asked. In the second the edge is found by its key, and unifying its head with the goal solves what the goal left open (`instantiate`, `curios-elab/src/resolve.rs`).

## Open

**How a test is written over `Try`.** Three ways, the third recommended:

| Way | The first program | The second | What it costs |
| --- | --- | --- | --- |
| **A name, and `Test/scope` kept**, one line over `Try/scope` whose body is a `Test(A)` | mended for whoever writes `Test/scope`, and as it is under `Try/scope` | as it is | a second name for one function, whose only work is to state a type, and a rule to remember: in a test, that one |
| **A name, and a rule of resolution**: a witness settles nothing its goal leaves open but through its own binders, and where its head states what the goal has open, the goal waits, as it does at an open key | as it is | refused as undetermined | the rule every witness is found by, read and measured over `/std`, for one edge |
| **A type of its own over `Try(Failures, A)`**, its representation private | not met: `Test/scope` takes a body that is a test, and a check under `Try/scope` is refused in either order, no edge leaving a test | not met: the edge is keyed `Try` into `Test`, and there is none from a `Try` into a `Try` | `Test` keeps `pure`, `bind`, `scope`, a `Monad` witness and the edges from `Io` and from a `Try`, each a line over `Try`'s |

- **Why the third.** Neither program is met today either, and for the same reason: `Test` is a head of its own. The third keeps that, and takes out what the stage is for, the second sequencing. Built as a structure over the stage before it on 2026-12-25, `/std` checks whole and the module is 85 lines, comments aside. The first program under `Try/scope` is refused in either order with one report, and accepted in either order under `Test/scope`; the second is refused, wanting an edge from a `Try` to a `Try`, with no word of a test. The first two together would be needed to mend both programs, and leave a test one failure among others, which a step of a region can choose.
- **What it gives up.** `Try/pure` and `Try/scope` do not serve in a test, `Test/pure` and `Test/scope` do, as today. `Test` stays a monad-shaped type that is nominal, as `.claude/rules/curios.md` has them.
- **A structure, as `/std` writes its other types over another**, `File`, `Uuid` and `Try` itself among them, and as `documentation/language.md` teaches a monad of one's own. The text form makes a test at a family it reads as an inductive, in three places which a structure changes: `test_read` (`curios-surface/src/core_text/item.rs`), `test_declared` (`curios-surface/src/spelling.rs`) and `Definition::test` (`curios-core/src/definitions.rs`). An inductive of one case would leave them alone, and say one case of what has none. The report of a program closed by a test compares heads, and needs nothing.

**Leaving `Test` as it is** is open as well. Nothing a program does fails for it: what the stage buys is one sequencing where there are two, and a shorter module.

## Stages

3. **A test is a `Try` beneath.** `Test(A)` in the way chosen, over `Try(Failures, A)`, `Failures` a first check that failed and the rest, private to its module and read by `Test/run`; `bind`, `step`, `all` and `run` over `Try`'s own. Check: `cargo curios test` reports the same failures, in the same words, over `/std`'s tests; a failing action under a `!` in a test still fails it with its error shown; the first program above is accepted in either order with `Test/scope`, and refused in either order with `Try/scope`; and the second is refused with no test named.

## Verification and retirement

Verified by its stage's check. Retired once [the decision on tests](../../design/tooling/a-test-is-a-declared-description-and-a-proof-is-a-let.md) says what a test is written over, and why it is a type of its own.
