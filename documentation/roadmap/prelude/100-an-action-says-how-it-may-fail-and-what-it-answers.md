# An action says how it may fail and what it answers, and nothing of where it runs

**Adopted by the user on 2026-12-25.** The type of an action over a file, a connection or a child stops naming the scope it runs in, and so does the resource's own. Each signature that opens or uses one says what it does and how it may fail, one set of functions runs actions side by side whatever they use, and most of the lifts `/std` writes by hand go. A use of a resource after its scope has ended is then answered when it runs, where today most are refused before.

**Its next step is a delivery**: stage 1. It waits on nothing.

## What is wrong today

- **A scope in an action's type is written everywhere the action goes.** Before it stood there (`258282cee~1`), `/std` wrote `Monad/lift(` 8 times and declared 8 `Monad/Lift` witnesses. At `8e8440196` it writes 84 and declares 14. By the same count, stage 1 leaves about 13 and 8, and the last stage about 9 and 4. 78 public declarations name a scope or a monad that stands for one, by a search of their heads. A connection's handler is `(@c: Io/Scope, Socket(c), @_: Io/Scope/Outlives(o, c)) -> Io/Within(c, {})`, and `Io/copy` states five premises.
- **What runs actions side by side is written again for each place.** `both` stands three times, `all` and `scope` as well, and `Try/all` has no form for a scope's actions.
- **The run-time answer is needed all the same.** A file closed by hand, a release that reaches a file opened after it, and a program that compares two scopes' depths each use a resource that is gone. So `closed` and `none` exist whatever the types refuse.
- **Nobody has made the mistake the types refuse.** The specification that put them there said that nothing in `/std` or `programs/` took such a route, and no program under `programs/` opens a scope.
- **`Try(M, E, A)` states a base that nothing varies.** Every `Try` in `/std` and `programs/` stands over `Io` or over a scope's action.
- **`Test` is a third kind of action**, with a monad, a sequencing and a `scope` of its own.
- **What a scope does with its children and its releases is not said where a program's writer looks.** Shown on 2026-12-25 by running each. A body that spawns two children that print and then answers prints nothing: neither child ever starts, where the documentation of `Io/scope` says that children "still running" are cancelled; with `Io/Scope/join_all(s)` as its last act it prints both. An `Io/timeout` of 50 ms over a scope whose release sleeps 3 s answers after 3 s, and neither `Io/timeout`, `Io/select` nor `Proc/exit` says that a release that waits holds the answer. By reading: `Tty/raw` alone says that a run that traps releases nothing; `http/Server` does not say that a handler that opens something opens it in a scope of its own, the one it is handed being the server's; and `language.md` never says what a scope is.

## The design

Two types of action, and a name for one use of the second:

```crs
Io(A)                                                        -- cannot fail
pub struct Try(E: Type, A: Type): Type { Io(Result(E, A)) }  -- may fail with an `E`
pub let Test(A: Type) -> Type => Try(Test/Failures, A);      -- fails with the checks that failed
```

A scope is a plain value that opening, spawning and deferring take:

```crs
Io/scope(body: (s: Io/Scope) -> Io(A)) -> Io(A)
Try/scope(body: (s: Io/Scope) -> Try(E, A)) -> Try(E, A)

Io/Scope/spawn(s: Io/Scope, child: Io(A)) -> Io(Io/Scope/Task(A))
Io/Scope/Task/join(t: Io/Scope/Task(A)) -> Io(Option(A))
Io/Scope/defer(s: Io/Scope, release: (Ended) -> Io({})) -> Io({})

File/open(s: Io/Scope, path: Path, mode: Mode) -> Try(Io/Error, File)
File/read_all(path: Path) -> Try(Io/Error, Bytes)
Io/read(f: File, n: Nat, @positive: Holds(0 < n)) -> Try(Io/Error, Io/Chunk)
tcp/Listener/serve(host: Str, port: Port, handler: (Socket) -> Io({})) -> Io(Io/Error)
```

- **`!` works as today.** It carries an `Io` action or a bare `Result` into a `Try` region along a declared edge. An action with another failure is converted with `Try/map_failure`.
- **Three functions stand for each type of action, and why.** `Try/scope` is one line over `Io/scope`, and says that the body may fail. `Try/both` and `Try/all` do something else than `Io/both` and `Io/all`: the first failure stops the rest. `select`, `timeout`, `spawn` and `defer` are one function each.
- **`Test` is a name for a `Try`, and no type of its own**, against the rule of `.claude/rules/curios.md` that a monad-shaped type of `/std` is nominal and never an alias. That rule is for a type that would hide the monad it stands over; a name that states the failure hides none, and a struct in its place would ask again for a monad, a `scope`, a `both` and an edge of its own. The rule gains the case with stage 3.
- **Go:** `Io/Within`, `Io/Scoped`, `Io/Scope/Outlives`, `inside`, `both`, `try_both`, `all`, `select` and `timeout`, `Io/Cancel`, `On`, `Try/inside`, `Test/Within`, `Test/scope`, a scope's depth, and the monad `N` that `Tui` and `http/Server` take.

**What a late use answers.** Each is what the operation answers for a resource or a scope that is over, and no value is made up:

| A use once the scope has ended | Answer |
| --- | --- |
| read, write, flush, finish, accept, or any other operation on a resource | `closed` |
| an open | the resource opens and is closed at once, so its first use answers `closed` |
| `join` of a child cut short, or never started | `none` |
| `spawn` | a task whose child never starts, as when a body answers before its children do; its `join` answers `none`, and a program that never joins is told nothing |
| `defer` | the release runs at once, since what it waits for has happened |
| `join_all`, or a second `close` | done at once |

A program can meet some of these with nothing wrong in it. A release of the scope may use something opened after it was deferred, or call a function that defers or spawns. The others need a resource, a task or a scope kept past its scope on purpose.

**What it gives up.** A program that keeps a file, a connection or a child past the scope that opened it compiles, and learns of it only when it runs, by `closed` or `none`. If it spawns into an ended scope and never joins, it is told nothing.

**Rejected.**

- **The scope in a resource's type alone**, `File(s)`, with actions left plain. It refuses a file answered by its scope, and not an action over that file. Every function that takes a resource still carries a hidden parameter (decided by the user on 2026-12-25).
- **The scope in the action's type**, as Haskell's [regions](https://homes.luddy.indiana.edu/ccshan/capability/region-io.pdf) and [Bluefin](https://hackage.haskell.org/package/bluefin/docs/Bluefin.html) have it: what this specification takes out. [Eio](https://github.com/ocaml-multicore/eio), [ZIO](https://zio.dev/reference/resource/scope/) and [Effect](https://effect.website/docs/resource-management/scope/) keep scopes at run time.
- **One type of action, `Io(A)` short for `Try(Nothing, A)`**, as ZIO and Effect have it over subtyping. Without subtyping, a region whose failure is still open takes it from its first step, so swapping two lines changes what is accepted, and a `foreign` row would answer a second type beside it. **The same with every `!` going through the edge**, so that no order decides: the failure of such a region would be chosen by the search for a hidden proof, where a proof the compiler fills settles nothing else, and a fill that did refused `/std/Tui/Session`.
- **A function that cannot fail written over every failure**, `print(@E: Type, Str) -> Try(E, {})`. A program that ends in a `print` never learns its `E`, and every helper carries the parameter. Koka infers such types and [closes them for its readers](https://ar5iv.arxiv.org/html/1406.2061).
- **Failure as an ability a function is handed**, as Cats' [newest library](https://typelevel.org/blog/2025/09/02/custom-error-types.html) has it. An action's type could then not say that it cannot fail, which a release must.
- **A `spawn` that fails, or answers an `Option`, for an ended scope.** Every caller would handle a case that only a kept scope meets, and `join` already tells it.
- **A handle its type lets a program use once**: rejected in [the decision on waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md), and its reason stands.

## Stages

1. **Scopes leave the types.** Every resource, `Task`, `Tui`, `http/Server` and the streams' concepts as above, with `Try(Io, E, A)` still over its base. The documentation of `Io/scope`, `spawn`, `join` and `defer` says what a late use answers, and what a scope does with its children and its releases, as do `Io/timeout`, `Io/select`, `Proc/exit`, `http/Server` and `language.md`; why a scope cancels its children rather than wait for them is the decision on waits' already. Check: each row of the table is a test; no public signature names a scope but as a plain parameter; and the suites `concurrent`, `effects::region`, `host`, `tui` and `harness` pass, the tests that hold a refusal by scope now holding the answer in the table.
2. **`Try` states its failure and its answer.** `Try(E, A)` over `Io`; `raise`, `rescue`, `outcome` and `map_failure` lose their base and its `Monad` premise, and the edge between two bases goes. Check: `/std` and `programs/` hold no `Try` of three arguments; the compiler's tests over `Try(Option, ..)` and `Try(Job, ..)` go or use a wrapper of their own; a report of a missing edge reads as before but for the type.
3. **A test is a `Try`.** `Test(A)` as above, with one edge from a `Try` whose error can be shown. `Test`'s own monad, `Test/scope` and the edges from `Io` go. Three places in the compiler read `Test` as a family of its own, and read the name instead: the text form's reader and its writer (`curios-surface/src/core_text/item.rs`, `spelling.rs`), and the report for a program that closes with a test (`curios-elab/src/resolve.rs`). Check: `cargo curios test` reports the same failures, in the same words, over `/std`'s tests; a failing action under a `!` in a test still fails it with its error shown.

## What it meets

- [A release is a value](103-a-release-is-a-value-that-runs-once-early-or-at-its-scopes-end.md) waits on stage 1, and is then restated: `defer(s: Scope, release: Io({})) -> Io(Release)` and `release(r: Release) -> Io({})`. Its complaint that `Io/close` leaves its scope goes, and so does `Close`'s `On`.
- [A monad is read off a type in one place](../surface/105-a-monad-is-read-off-a-type-in-one-place.md) loses the one case `/std` meets, a `Try` over an outer scope.

## Verification and retirement

Verified by the checks of its stages. Retired once these say what is so:
- [The decision on waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md): the sentences on scopes in its paragraph on cancellation; the reasons "An action's type names its scope…" and "One scope outlives another by its depth…", which go; the rejection of one combinator over a scope's actions and others, which goes; and the rejection of naming the scope in every action, taken out on 2026-12-19, which returns with this specification's reasons.
- [A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md): the sentence and the reason that say a resource's type names its scope.
- [The decision on `Try`](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md): the base of a `Try`, and its exception for an outer scope.
- `documentation/language.md`'s paragraph on `Io`, one example in [A call fills one parameter group](../../design/theory/a-call-fills-one-parameter-group.md), and the reader's decision in `curios-prelude-build/README.md`.
