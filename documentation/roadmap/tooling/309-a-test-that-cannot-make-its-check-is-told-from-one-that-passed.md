# A test that cannot make its check is told from one that passed

**Not refined yet.** A test is what its author describes, and its runner reports what that description did: nothing is wrong with how a test ends today. What an author has no word for is a test that could not make its check. One that finds its machine lacks what it needs ends as its author wrote it, failing or passing, and whoever reads the run cannot tell it from one that checked. How a test says it could not make its check, what that outcome is called and what a run that holds one answers have no design, and none is drawn here: this is blocked on cases met in practice, a few tests whose author would have left one unrun, for a design to be drawn from, and none is met yet. What follows is what the tree shows and what peers do, and no part of a design.

## What is missing today

- A test can ask for what it needs and end early where that is missing. Probed at `ffab9683c`: one that reads `DATABASE_URL` through `Proc/env` and ends in `Test/pure(())` where it is unset is reported `1 passed, 0 failed`, having checked nothing.
- A test that ran ends `passed`, `failed`, `trapped` or `exited N` ([A test is a declared description, and a proof is a `let`](../../design/tooling/a-test-is-a-declared-description-and-a-proof-is-a-let.md)), and `skipped` is a tally's word for the tests a filter left out ([`curios test`](../../usage.md#test)).
- A test commented out takes its uses with it: a helper only it called is reported by `curios check` as an unused declaration. One whose body is a goal, `?`, stops the whole run, which exits 2.
- A test that reaches a row with no `browser` table is refused before a page is served, and the run with it ([Serving the tests](../../usage.md#serving-the-tests)), so nothing a test does as it runs answers for that.

## Cases met

None. A case is added here as it is met: the test, what kept it from making its check, whether that was known before the test ran or only as it ran, whether other checks of the same test ran, and what its author did instead.

## Known

- Nothing in the tree asks for it: none of the 387 tests of `/std` is disabled, and the one check that needs a public host is a step, `cargo xtask conformance https`.
- This repository's Rust tests have been ignored under 118 wordings of a reason, the distinct `#[ignore]` lines its history adds up to `ffab9683c`, sorted by their words: 90 name a measurement or a survey, 12 a test too slow or too large for the suite, 9 a known defect, 6 something the machine had to hold, and one gives none. None is ignored there any more. A measurement or a long check is [the bench's](../../../xbench/README.md), and no ignored test.

## What peers do

- **What the machine lacks.** [pytest](https://github.com/pytest-dev/pytest/blob/main/doc/en/how-to/skipping.rst) skips a test expected "to pass only if some conditions are met", one that needs another platform or a database that is not available. [Go](https://github.com/golang/go/blob/master/src/testing/testing.go)'s `Skip` is called as the test runs, and a test that failed first "is still considered to have failed"; [Zig](https://github.com/ziglang/zig/blob/0.13.0/doc/langref.html.in)'s test returns `error.SkipZigTest`. Swift Testing decided it before a test ran, by a trait, and [added a call that cancels a running test](https://github.com/swiftlang/swift-evolution/blob/main/proposals/testing/0016-test-cancellation.md) because some "test constraints are dependent on data that isn't available until the test starts"; an error recorded before the call still fails the test, and one case of a parameterized test can be cancelled while the others run.
- **What takes too long.** Rust's `#[ignore]` leaves out a test that is "very time-consuming" unless it is asked for ([The Rust Programming Language](https://github.com/rust-lang/book/blob/main/src/ch11-02-running-tests.md)), and is fixed when the test is compiled ([Iterating on Testing in Rust](https://epage.github.io/blog/2023/06/iterating-on-test)). Go's documentation skips one under `testing.Short()`, and [Alcotest](https://github.com/mirage/alcotest/blob/main/src/alcotest-engine/core_intf.ml) tags one slow.
- **What is known to fail.** pytest's `xfail` and [TAP](https://github.com/TestAnything/Specification/blob/tap-14-specification/specification.md)'s `TODO` are another form than a skip: a test expected to fail for now, reported where it begins to pass.
- **What is set aside while working.** [Elm](https://github.com/elm-explorations/test/blob/master/src/Test.elm)'s `skip` fails the whole suite, so that none is committed by accident.
- **What becomes of one left unrun.** Over 15 Java systems, [41% of disabled tests are never brought back](https://petertsehsun.github.io/papers/fse2021_disabled_test.pdf), and developers who disable one for a bug rarely open an issue to track bringing it back.

## Open

- Which of these the cases met ask for, and whether one form answers them.
- What an author writes: a step of the test's body, as `let () = Test/ignore()!;`, or something its declaration states; and whether a reason is written with it.
- What the outcome is called, how it stands beside a failure already found, and what becomes of the rule that a test's report can only add a failure.
- How a test ends whose `Test/all` holds a case that could not be checked beside cases that passed.
- What a run that holds such an outcome exits with, and whether a command line can have one refused, or such a test run all the same.

## Verification and retirement

Stated once a design is drawn from the cases met.
