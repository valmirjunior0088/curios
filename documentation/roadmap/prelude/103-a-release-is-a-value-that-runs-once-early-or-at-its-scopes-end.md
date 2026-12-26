# A release is a value that runs once, early or at its scope's end

**What breaks today.** `Io/Scope/defer` files a release that nothing can reach again, so a resource closed by hand is closed by a second action beside its release: a scope that opens and closes in a loop grows without end, and the close is an action no scope names. And what a release is told is untrue of a body that raised, so a connection says in good order that a message it broke off is whole. Instead a release is told nothing and is a value: whoever holds it runs it early, the scope runs what is left, and each runs once.

**Its next step is blocked** on stage 1 of [An action says how it may fail and what it answers](100-an-action-says-how-it-may-fail-and-what-it-answers.md), which takes the scope out of the types of `defer` and of every release, and with it the signatures below. Released, it is restated over them, and its next step is a delivery, stage 1.

## What is wrong today

- **A message a handler broke off is ended in good order.** With the compiler built from `47fb5883f`, a `Listener/serve_tls` handler that reads, writes "half a mess" and answers `{}` leaves its peer, over a real connection, those bytes and then a clean end, the closure alert. The same handler ended by `Proc/exit` leaves it "EOF occurred in violation of protocol". The scope's releases are told `finished` (`using`, `curios-prelude-build/std/Io.crs`), and a connection's then ends the sending half (`courtesy`, `curios-prelude-build/std/tcp.crs`). The alert is there to tell a whole message from a cut one: "If a transport-level close is received prior to a "close_notify", the receiver cannot know that all the data that was sent has been received" ([RFC 8446 §6.1](https://www.rfc-editor.org/rfc/rfc8446.txt)). A handler that answers `{}` has dealt with its failure by the time its scope ends, so no word for how a scope ended could tell the two apart.
- **A body that raised is told `finished` as well.** `Try/scope` runs a body whose failure is a value, so a release that prints what it is told prints `finished` after `Try/raise`, and `cancelled` after `Proc/exit`. By reading, a connection opened in such a body is ended in good order too.
- **That release may wait on its peer without end.** It flushes and finishes once the body has answered, where the body can no longer bound it.
- **A resource closed by hand keeps its release until its scope ends.** `deferred` (`curios-prelude-build/std/Io/Scope.crs`) adds to the scope's list and nothing takes from it. With the compiler built from `47fb5883f`, a program that opens and closes a file in one scope peaks at 67 MB after 100,000 rounds and at 128 MB after 200,000; with a scope for each round it peaks at 41 MB. Such a program is one that works in one long scope, a handler of `http/Server` that opens in the server's scope among them.
- **`Io/close` leaves its scope.** `Close` has no `On`, where `Read`, `Write` and `Finish` have, and answers `Io({})`. So `Try/pure(Io/close(f))` is accepted as a scope's answer where `Try/pure(Io/read(f, 8))` is refused, against [A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md), which says that the type of every action over a resource names its scope.

## The design

Settled by the user on 2026-12-25: a release is told nothing, and a program ends its own messages with `Io/finish`.

```crs
--- A release deferred to a scope: it runs once, when it is asked for or when the scope ends, whichever comes first.
pub struct Release(_: Scope): Type {
    Nat,
}

pub let defer(s: Scope, release: Within(s, {})) -> Within(s, Release(s))
pub let release(@s: Scope, r: Release(s)) -> Within(s, {})
```

- **A scope keeps its releases in a list, the newest first**, each beside its number. `Releases` holds the list, the next number and whether the scope has ended. A number is never given twice, so a release asked for again finds nothing. What a scope holds is what is still open.
- **A release is taken out of the list and then run**, the taking one `Box/change`. No branch runs between the look and the removal, so two that ask for one release cannot both find it, and a release that asks for itself finds nothing.
- **The taking walks from the newest, and stops at the first number below the one asked for.** It is one step where what is closed was opened last, and otherwise as many as were opened since and are still open. The program that pays most holds many resources in one scope and closes them in any order, as a server that writes to all its connections does; how many it can hold is the system's limit on open descriptors.
- **The scope's end takes them out one at a time**, the newest first, each run however the one before it ended. So a release that asks for another finds it, and the scope then does not.
- **A resource holds its release, and its `Io/close` runs it.** `File(s)` is its handle and a `Release(s)`, and closing it early is the scope's release, run early. `Close` gains `On`, as the other three have it: a scope's resource is closed in its scope's monad, and a `Handle` or a standard stream in `Io`. A child's pipes are closed with it by the child's one release, so `Io/close` of a pipe closes its handle, and that release then finds it closed.
- **A scope closes and says nothing.** What a peer is to hear is the last act of whoever wrote the message, `Io/finish`, which a body that raised never reaches.

| A release asked for | What happens |
| --- | --- |
| by a release, of one that has not run | it runs there, and the scope does not run it again |
| of one that has run or is running | nothing, at once: the second to ask does not wait for the first |
| once the scope has ended | nothing |
| `defer` to a scope that has ended | the release runs at once, and the `Release` answered finds nothing |

**A release cut where it waits goes no further**, early as at the end. One asked for early is then not run again by its scope, where today the scope's close stands behind a close by hand; `release`'s documentation says so. No close waits, so no resource of `/std` meets it.

**Rejected.**

- **Telling a release three outcomes**, a success, a failure and a cut, as [Cats Effect](https://typelevel.org/cats-effect/docs/std/resource), [ZIO](https://zio.dev/reference/resource/scope/), whose finalizer "receives the `Exit` value the scope was closed with", and Haskell's [`exceptions`](https://hackage.haskell.org/package/exceptions/docs/Control-Monad-Catch.html) do. A failure is an exception there, which the scope sees pass; here it is a value, which `Io/scope` cannot look into, so `Try/scope` would need a second way in. And it would still tell a success of a body that dealt with its own failure, as a server's handler must. The body knows, and says it.
- **A connection ended by `Listener/serve` once its handler has answered**, which says of a message the handler broke off that it is whole. A handler that forgets `Io/finish` leaves its peer a failure to report instead.
- **A map from a number to its release**, which finds any of them in a few steps, and adds 135 functions to the 595 of a program that opens one file. **Cells linked to their neighbours**, from which a release leaves in one step: a cell would hold itself through a box, which positivity refuses. **A box for each release, swept from the scope's list once it has doubled**: a figure for when to sweep, and up to twice what is open held.
- **`defer` as it is, with a second function that answers a `Release`**, as Eio has `on_release` and [`on_release_cancellable`](https://github.com/ocaml-multicore/eio/blob/main/lib_eio/core/eio__core.mli): every opener wants the second.

Peers for the value: Eio's file "is manually closed", and its hook is removed; `resourcet`'s [`release`](https://hackage.haskell.org/package/resourcet/docs/Control-Monad-Trans-Resource.html) will "call a release action early, and deregister it from the list of cleanup actions".

## Stages

1. **A release is told nothing, and a message is ended by who wrote it.** `Ended`, `courtesy` and the second release of a connection go, and with them the argument through `using`, `released`, `each` and `deferred`; `defer` takes a `Within(s, {})`. `exchange` (`curios-prelude-build/std/http/Client.crs`) finishes its connection once the reply is read, where the request was written whole; `http/Server`'s `send` does so already. `Socket/connect`, `Socket/connect_tls`, `Listener/accept`, `Listener/serve` and `Listener/serve_tls` say in their documentation that the scope closes the connection and says nothing, and that a TLS peer reads an end without `Io/finish` as a failure. Of the 26 `defer`s of `/std`, 15 are its tests'; the compiler's tests hold 28 and the browser's harness 8, some of which print how a scope ended to show an order and print a word of their own instead. Check: over the scripted host, a connection whose body raises after a write is closed with no finish, and its control, whose body finishes, is finished and then closed; the same two for a handler of `Listener/serve`; and a body's finish cut where it waits still leaves the connection closed, in place of `a_connection_whose_courtesy_is_cut_is_still_closed`.
2. **A release is a value.** `Release(s)`, `release` and the numbered list; `File`, `Socket`, `Listener`, `Tty` and `Serial` hold their release; `Close` gains `On`. Check: the program above peaks at its control's memory at 100,000 and at 200,000 rounds; each row of the table is a test of `/std/Io/tests/waits`; and `Try/pure(Io/close(f))` is refused as a scope's answer, where the same close sequenced in the scope is accepted; and 1,000 and 10,000 releases deferred to one scope and asked for oldest first are timed beside the same asked for newest first, the figures put to the user where the first is felt.

## What it does not do

- A release is not handed to another scope, nor dropped without being run, as `resourcet`'s `unprotect` drops one. Both need a `Release` to leave its scope's list, which this makes possible; [the instances' specification](../runtime/301-a-program-spreads-its-work-over-instances-that-share-nothing.md) is the first that would use it.
- That a signal runs the releases is a change of its own; whether a scope waits for its children is not settled here.
- A child keeps its one release until its scope ends, a child waited for included: 20,000 of them in one scope peak at 41 MB, beside 40 MB with a scope for each.
- The two families of combinators stay, an entry of this area.

## Verification and retirement

Verified by the checks of its stages, with the suites `concurrent`, `harness::resource`, `host::cut`, `host::net`, `host::http`, `host::proc` and `host::suspension`, `/std`'s own tests and the browser's harness green. Retired with [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md) stating what a scope keeps, that a release is told nothing and why, and the rejected paragraph above; [A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md) says by then what is so.
