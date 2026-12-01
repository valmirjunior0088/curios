# A resource and what uses it name their scope

**Not refined yet.** This is a wart on a critical path: every program that opens a file, a socket or a child process does it in a scope, and no type says which. So a resource leaves the scope that releases it, under a type that names no scope, and the mistake is found only where it runs. More is written over those types each day, so it is taken soon, and breaking every signature it touches is no reason to wait (decided by the user on 2026-12-01). What follows is a draft: what the models show is settled, and the design and its stages are not.

**Its next step is a bounded investigation, stage 1.** It ends in a design decision, with the stages after it restated, or in what keeps the types from being written.

## What is wrong today

- **A scope hands its body a value, and nothing else names it.** `Io/scope` takes `(Scope) -> Io(A)` (`curios-prelude-build/std/Io.crs`), and `File/open(s, path, mode)` answers a `File`, whose type holds a handle and names no scope (`File.crs`). `A` may be that `File`, or a function that reads it, and a channel or a box may carry either past the body's end.
- **Only a rule at run time answers it.** A release deferred to a scope that has ended runs at once ([A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md)), so the misuse leaks no descriptor. Before that rule, at `eca9bb1ea`, `Io/scope((s) => Io/pure(() => File/open(s, …)))` answered a function whose ten calls left ten descriptors open.

## Known

Each case is checked on standard input over the code of `de57b319a`, on a model: an action that names its scope, `In(s, A)`, over `Io(A)`; `scope`, which takes a body `(s: Region) -> In(s, A)`, so that `A` cannot name `s`; and a file that is opened by an action naming the scope. Each run held one control that is accepted and one that is refused.

- **Both the resource's type and each action on it have to name the scope.** An action indexed by its scope does not keep in a file whose type names none.

  | The file's type | The action that reads it | The file answered by the body | A function that reads it answered by the body |
  | --- | --- | --- | --- |
  | Names no scope, as today | Names no scope | accepted | accepted |
  | Names its scope | Names no scope | refused | accepted |
  | Names its scope | Names its scope | refused | refused |

- **An inner scope uses an outer one's file by a proof that it was opened inside it.** `nested` hands its body the new scope `t` and an `Inside(t, s)`, and `within` takes that proof and an action of `s` and answers one of `t`. The outer's file is read so in the inner scope, and in a third opened inside that, by two conversions. Refused are the same read with no conversion, the conversion backwards, and the inner's file or the proof itself answered to the outer.

- **What names a scope may leave packed with it, and is of no use outside.** A body may answer `{r: Region, file: Held(r)}`, since that type names no scope of its own. A read of the packed file is an action of the packed scope, and is refused in a new scope.

- **The types are opaque.** In a module of their own, a scope made up outside it and an action opened outside it are each refused as private. Were either public, a program could make a scope or run an action out of its own.

- **The refusals do not say what is wrong.** Each of a file or a function leaving reads as a type mismatch, such as ``inferred: `In(s, Held(s))` `` against ``expected: `In(s, ?)` ``, and none says that something leaves its scope.

- **What it reaches**, counted by a search of the text and so near to it: in `/std`, its tests left out, 24 declarations in 12 files take a `Scope`, and 229 in 36 files answer `Io` or `Try`, some of them both. Not each of the 229 uses a resource. `Io`'s `Read`, `Write`, `Finish` and `Close`, and `Io/Reader`, are what streams are used through, and `tcp`, `http`, `Proc`, `Serial`, `Tty` and `Tui` are written over them. 18 files of the compiler's tests open a scope, and none of the 32 programs under `programs/` does.

## Peers

- **Haskell's lightweight monadic regions** quantify a region's computation over a type that stands for the region, so that nothing whose type names it is answered out of it ([`regions`](https://hackage.haskell.org/package/regions-0.11/docs/Control-Monad-Trans-Region.html); [Kiselyov and Shan](https://homes.luddy.indiana.edu/ccshan/capability/region-io.pdf)). Their regions are monad transformers; here a scope is a value that a type names, so no transformer is stacked for each.
- **Trio** raises on a nursery "closed to new arrivals" ([`_run.py`](https://github.com/python-trio/trio/blob/main/src/trio/_core/_run.py)), and **resourcet** throws `InvalidAccess` on a release map that is closed ([`Internal.hs`](https://github.com/snoyberg/conduit/blob/master/resourcet/Control/Monad/Trans/Resource/Internal.hs)): the rule at run time that stands today.
- **ZIO** gave up a second effect type for resources, because "ZIO has more operators than ZManaged" ([its migration guide](https://zio.dev/guides/migrate/zio-2.x-migration-guide/)). Here it is a caution: a scoped action beside `Io` with fewer functions over it would be the same.

## The draft

- **An action names the scope it runs in.** What opens or uses a resource answers an action of its scope, and one that needs none stays `Io`. A `Try` is over either.
- **A resource's type names its scope**: a file, a socket, a listener, a child, a serial port and the terminal.
- **A scope opened in another hands its body the proof**, and the one conversion goes inwards.
- **Each is opaque to all but the module that declares it.**

## Open

- **What `!` does.** A body sequences actions of its own scope, of those outside it and of none, and `!` wraps an action by a declared `Monad/Lift` ([A fallible operation returns `Try`, and `!` lifts along declared edges](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md)). A lift from `Io` is one witness. One from an outer scope needs that scope's proof, and an embedding never chains, so two scopes out is not one edge after another. Whether a premise the body is handed may be such an edge was not tried. Written out, each conversion is a call, as in the model.
- **What children are.** `Scope/spawn`, `both`, `all`, `select` and `timeout` take actions, which may belong to different scopes, and a `Task(A)` outlives the call that starts it.
- **What holds a resource.** A struct or a map that does names its scope, and so does each type over it, up to a server's state.
- **What becomes of a scope that `Io` carries itself**, or that the description reads as it runs, as resourcet's `ResourceT` reads its release map, so that no program holds one. Neither was tried.
- **What the refusal says**, and whether a report can tell that the type it could not solve names a scope's binder.
- **The names**, `In`, `Inside` and `within` being the model's.
- **What of the rule at run time stays**, for what a type does not see.

## Stages

Each leaves `/std` building and its tests passing. Those after the first are a draft, and the first restates them.

1. **The design.** It answers *Open*, its first two questions first, each by a model put to this tree's compiler or by what keeps one from being written. Check: a design decision filed, which holds each model as a case that is accepted or refused.
2. **The scope's action.** Its type and its proof of nesting, their module, and `!` over them, beside `Io` as it stands. Check: each case of the models is a test of the library's.
3. **What a report says.** A refusal of what would leave its scope says so and names the scope's binder. Check: the report of each way out, held by its words.
4. **Files and streams.** `File`, `Io`'s four stream concepts and `Io/Reader`. Check: a file leaves its scope in none of the model's ways.
5. **The other resources.** Sockets and listeners, with `http` over them, child processes, serial ports and the terminal. Check: the same of each.
6. **Children.** `spawn`, `both`, `all`, `select` and `timeout`, as the design states them. Check: as the design states.

## Verification and retirement

Every resource of `/std` is named by its scope, and so is each action on one. The programs that the models refuse are refused over `/std` itself, by reports that say why, and `/std`'s tests and the compiler's over the host pass. The specification is retired with the decision of stage 1 and `documentation/language.md` stating what a scope's types hold, and [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md) stating what is left to the rule at run time.
