# An action says how it may fail and what it answers, and nothing of where it runs

**Adopted by the user on 2026-12-25, and one stage is left, not refined yet.** An `Io(A)` cannot fail and a `Try(E, A)` fails with an `E`. A test is a third kind of action beside them: an inductive of three cases, with a sequencing, a scope and a running of its own. Written over `Try`, it leaves `/std` one sequencing of what may fail, and what a check found is a failure as any other is.

**Its next step is the user's answer** to the question under *Open*. Built as adopted, a test lets the order of two lines decide whether it is accepted, and one line taken out of it mends that.

## What is missing today

- **`Test` does by itself what `Try` does already.** `Test(A)` (`curios-prelude-build/std/Test.crs`) is a success, a list of failed checks, or an `Io` of another test. `bind`, `step`, `gathered` and `finish` each walk the three cases, and `scope` runs its body to its end to hand a failure past the scope. The module is 113 lines, comments aside, and 58 as *Open* recommends it.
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

**Without that edge both are right.** Run on 2026-12-26 over `main`'s compiler, with `Test` that name, the edge taken out, and the function it called made public as `Test/of`:

- The first program is refused in either order, and accepted in either order with `Test/of(File/open(..))!`. A file that is not there is one failed check.
- The second is refused, wanting an edge from `Try(Io/Error)` to a `Try` whose failure is still open, with no word of a test. Its control runs.
- `/std` checks whole and its 446 tests pass, none of them changed: the one use of the edge in `/std` is the body of `Test/try`.

## Open

**How a test is written over `Try`.** Four ways, the first recommended:

| Way | The first program | The second | What it costs |
| --- | --- | --- | --- |
| **The name, and no edge from a `Try` into a test** | mended: one answer in either order | mended | a word, `Test/of(..)`, at each action in a test that can fail, and an exception to the rule that such a type is never a plain name |
| **A type of its own over `Try(Failures, A)`**, its representation private | not met: under `Test/scope` it is accepted in either order, under `Try/scope` refused in either order | not met | `Test` keeps `pure`, `bind`, `scope`, a `Monad` witness and the edges from `Io` and from a `Try`, each a line over `Try`'s, 85 lines in all: a second kind of failing action still |
| **The name, the edge, and `Test/scope` kept**, one line over `Try/scope` whose body is a `Test(A)` | mended for whoever writes `Test/scope`, and as it is under `Try/scope` | as it is | a second name for one function, and a rule to remember: in a test, that one |
| **The name, the edge, and a rule of resolution**: a witness settles nothing its goal leaves open but through its own binders, and where its head states what the goal has open, the goal waits, as it does at an open key | as it is | refused as undetermined | the rule every witness is found by, read and measured over `/std`, for one edge |

- **Why the first.** The edge is the only one in `/std` that makes one failure another without a word, and both programs come of it. Without it a test is a `Try` and nothing beside it: `Try/pure`, `Try/bind` and `Try/scope` serve, and `Test` keeps what only a test has, its checks, `step`, `all`, `of` and `run`.
- **What whoever writes a test notices.** `File/open(..)!` stands bare in a test today and is written `Test/of(File/open(..))!`. One word serves a whole region that fails alike, `Test/of(Try/scope(..))!`. Rust's tests write `?` or `unwrap()` at each such call, a test being free to answer a `Result` ([its reference](https://doc.rust-lang.org/reference/attributes/testing.html)), and Go's an `if err != nil` with a `t.Fatal` ([`testing`](https://pkg.go.dev/testing)).
- **What the report has to say.** Where a `!` finds no edge, the advice beside it is given only where the region is no `Try` (`diagnose_embedding`, `curios-elab/src/resolve.rs`), and a test's region is one. So an author who forgets the word is told of two failures and of no way out; and where a scope opens a file first and checks after, the check is what is refused, the region's failure being the file's by then. Between two `Try`s the report names `Try/map_failure`, and where either fails as a test does, `Test/of`.
- **`Test/try` goes.** `Test/try(thunk)` is `Test/of(thunk())!` and then the test it answers. `/std` never uses it.
- **What it gives up.** A failed check is a failure as any other, so `Try/rescue` and `Try/outcome` can drop one, and `Try/both` stops at the first. What it found is still told by `Test/run` alone, and `Test/run` can drop one today.
- **Where the compiler takes a test's type for an inductive**, it reads the name's declaration instead: `test_read` (`curios-surface/src/core_text/item.rs`), `test_declared` (`curios-surface/src/spelling.rs`) and `Definition::test` (`curios-core/src/definitions.rs`). A program closed by a test is told so by what its failure is, since a `Try` closes a program.

**Leaving `Test` as it is** is open as well. Nothing a program does fails for it: what the stage buys is one kind of failing action where there are two, and a failed test that always holds a failure, which a comment promises today.

## Stages

3. **A test is a `Try`.** `Test(A)` names `Try(Test/Failures, A)`, `Failures` a first check that failed and the rest, its fields the module's own; `step`, `all` and `run` are written over `Try`'s functions; `Test/of` makes an action that can fail a part of a test; and `Test/pure`, `Test/bind`, `Test/scope`, `Test/try`, the `Monad` witness and the three edges go. With it, the three places of the compiler above, the report of a test that closes a program, and the advice of a missing edge between two `Try`s. Check: `cargo curios test` reports the same failures, in the same words, over `/std`'s tests; the first program above is refused in either order and accepted in either order with `Test/of`, and each refusal names `Test/of`; the second is refused with no test named; and a program closed by a test is told that it is one.

## Verification and retirement

Verified by its stage's check. Retired once [the decision on tests](../../design/tooling/a-test-is-a-declared-description-and-a-proof-is-a-let.md) says that a test is a `Try`, why no edge leads into one, and what may drop a failed check; and once `.claude/rules/curios.md` states the exception.
