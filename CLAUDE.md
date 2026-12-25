# CLAUDE.md

Curios is a dependently typed functional language implemented in Rust 2024, compiled from Curios (`.crs`) through Curios/Core, Curios/ANF and Curios/CPS to WebAssembly-GC and run under Wasmtime. What a crate owns is its `Cargo.toml` description and `README.md`; why the language and toolchain are the way they are is `documentation/design/`; pending work lives under `documentation/roadmap/`, filed as [Pending work is owned by its specification](documentation/design/pending-work-is-owned-by-its-specification.md) states. Read the owner, never a copy.

## Working here

- Investigate, explain and propose freely; change the repository only as the user authorized, narrowly. Keeping formatters and linters passing on touched code is in scope.
- A problem you were not asked to solve is a finding: state it once, with its evidence, and the user decides whether it becomes work. Don't reopen what the user settled. Stated reasoning — a decision's rationale, a **Rejected** paragraph, a comment saying why — is weighed three times over where a question is asked of it: what it claims, whether the code is still what it argues about, and whether its premise still holds; where one no longer holds, that is said plainly.
- Where more than one design is reasonable, present the alternatives with their trade-offs, recommend one, and wait.
- Prefer the fix that bears load long-term to the narrow patch: Curios promises no stability yet, so a breaking change is welcome where it is the right shape.
- No answer is made up. Where a fact is missing — a lookup that can miss, an arm that should not happen, a bound the checker asks for, an error in hand — no value stands in for it: no default, mask, clamp, padding, empty text or swallowed error. The type carries the fact, whoever knows it hands it over, or the miss is answered as a miss. Where that is bigger than the change at hand, or another owner's to make, the case is left refused or not offered, what is missing is filed, and the report says so: that is finished work, and a stand-in is not, whatever comment says it does no harm.
- A hazard is met first by the restriction that kept the subsystem unambiguous before it, and by a new mechanism only where none does.
- A missing piece that is a shared owner's own job extends the owner; another concern is composed beside it. Never a second engine, and never a foreign concern stuffed into an owner.
- A type whose only job is to forbid a use is a cost: find the choice that opened the gap, and split the job so the dangerous half is never a value.
- A name that collides is settled by listing each claimant and what the word means there: the language's own sense keeps it, and the others are renamed to what they hold.
- A recommendation that adds a crate, a shared dependency row or a file says so, with the count of what it moves, beside the smallest alternative.
- Uncommitted changes are the user's, and other sessions commit to `main` while you work: never revert, reformat or stage what you did not write. Stage each file by its name, never a directory, `-A`, `-u` or `.`. Never discard work with a reset or a checkout.
- A scripted edit names the tracked files it rewrites: a sweep of the directory also reaches the worktrees under `.claude/worktrees/`, the trees under `.claude/scratchpads/` and the grammar clone under `editors/zed/grammars/`.
- The main checkout has one holder at a time, a leader (`/housekeeping leader`) or a gatherer (`/hunt-false`), each naming itself in `.claude/leader` or `.claude/gatherer`, which git ignores. While a session `ListAgents` lists holds it, no other session a command starts writes the checkout's tracked files but as that holder allows. What each role does is the command's that starts it.
- A session works in the tree it was handed: the main checkout, or the worktree under `.claude/worktrees/` its command made for it. A second tree is for side work that must not touch that one — a probe patched in, a copy instrumented or measured — and goes under `.claude/scratchpads/<name>/`, which the checkout ignores, as a detached worktree (`git worktree add --detach`), so no branch is lost with it. A new tree, a second one or a worktree a command makes, takes what the main checkout built and fetched, `cp -a --reflink=auto --parents */.artifacts <tree>/` from that checkout's root, and runs `cargo xtask compiler launcher` before its first build. It is ephemeral: anyone may delete it at any moment, and `git worktree prune` forgets it. Nothing kept there is relied on past the run that reads it, and no work that is to land is done there.
- Every change a tool's automatic fix makes is read before it is kept.
- Commit only when asked: one imperative, capitalized line, a few words naming the change — no body, trailer or co-author — on `main`. Push nothing without the user's word for that push; a passing handoff is not that word.
- A fix to a commit of yours not yet pushed is folded into it, tip or not, never a commit after it: committed as `git commit --fixup=<commit>` and folded by `GIT_SEQUENCE_EDITOR=true git rebase -i --autosquash <base>`, the base being the commit the history sits on — on a branch `git merge-base HEAD main`, never `main`, which another session may have moved. A commit a document cites by its hash is restated where a fold or a rebase moved it.
- Don't delegate to subagents unless asked. Stop only your own processes, by exact PID.

## The compiler is the interface

A claim about what a Curios program means is a hypothesis until this tree's compiler answers it: `cargo curios`, from the repository's root, after `cargo xtask compiler launcher` once per checkout. An installed `curios` is another build.

- Probe on standard input, never with a file left in the tree: `cargo curios run - <<'CRS' … CRS`.
- `check -` reports every error, goal and lint as `run` would: each item the parser could not read and each refusal of elaboration, at once. A stage speaks only where those before it passed, and the certifier names its first refusal alone, so iterate.
- A probe has a control that comes out the other way, and its verdict is read before its figures: a probe refused for another reason shows nothing.
- `?` is the type oracle: `let y: ? = e` reports `e`'s type; a bare `?` reports the scope, the expected type, what blocks it and candidate fits.
- `wonder --stage <rung> -` reprints the program at one pipeline rung, `text` through `wasm`.
- A file is analysed in the unit whose `mod` lines reach it. A file under `curios-prelude-build/std/` compiles as the package `std` over the archived prelude, so a question costs the closure of the edit; its tests are each subject's private `tests` module, run by `cargo curios test --manifest curios-prelude-build/std/curios.toml`, and `--filter /std/<Subject>/tests` narrows a run to one.

Every other fact is on disk: `documentation/language.md` for Curios itself, `curios-prelude-build/std/` for idiom and signatures, `.curios/cabinet/sources/` for dependencies.

## Build and check

- `cargo xtask <task>` runs a task of the files `xtask/tasks.toml` and `xtask/tasks/*.toml`, where every step is stated once: a path such as `cargo xtask compiler lint` names a group or a step, a group runs every step it holds, and `--help` at any depth lists what is there. `cargo xtask compiler launcher` builds the launcher the compiler embeds, once per checkout.
- Between any two steps of a larger effort, after its last, and as the whole check for a focused change: `cargo xtask format`, then every step that reads Rust — `cargo xtask compiler lint`, which holds the formatting too, and `cargo xtask docs build` last, the one step that follows a link — of which the first elaborates the prelude for the state of the sources and the rest take its images; plus, by name, the tests the change wrote and those it could break, in one run of minutes. A failure is run again alone, never with a suite. What no named test catches is [the handoff](.claude/commands/housekeeping.md#the-handoff)'s to find. Test code and Markdown keep lines of their own:
  - Test code alone: the tests it changed, by name, in one run however many crates they sit in, since one `--filterset` reads every crate of the compiler's: `cargo xtask compiler test --filterset 'test(~<a test of curios-elab>) | test(~<a test of curios-verdict>)'` runs both.
  - Markdown alone: nothing, and it is committed at once.
- Before a worktree lands, once, after its rebase: the same steps, with the tests of every crate its branch touched in place of the named ones, in one run with a `--package` for each, `cargo xtask compiler test --package <one> --package <other>`, or `cargo xtask jig test` where they are the jig's, and where the branch touches `curios-explicate`, `curios-cps`, `curios-emit` or `curios-wasm`, the corpus tests that reach it, `curios-prelude`'s. A crate's tests are written to catch most of what a change to it could induce or surface; the full suite is the handoff's, run only where the user asks for it.
- Every step, `cargo curios`, `cargo xboard` and `cargo xbench` read [one build](xtask/README.md#every-step-that-builds-no-product-shares-one-build), the whole workspace with every feature. A cargo command that names a package is another set of features, and compiles again every crate beneath it: name none, and narrow a test run by the step's own `--package` and `--filterset`.
- No `cargo check`, and no retaking of measurements — name any figure the change may have moved. While a check runs, draft the next step in a scratchpad mirror, not in the tree.
- Run a long command as a tracked background task with nothing after it and its output unredirected: the harness keeps the whole of it, both streams, in the file it names at the launch, where the user can watch it, and the task's notification reports the command's own exit code. Read that file for what a run printed, never the run again; report a finished check by the runner's own lines. Never detach one with `&` or add a shell that waits on it.

## Where the rest is

- `.claude/rules/` holds the Rust, Curios and documentation conventions, and one file per area of the workspace with what a change there must also inspect. The harness loads one where its Read tool opens a matching file and at no other reading: open the first file you touch in an area with that tool, whatever you read the rest with.
- `.claude/commands/` holds what a session is asked to run by name; what a session does unprompted is stated here or in a rule.
- Before proposing a capability, read the applicable findings and specifications under `documentation/roadmap/`. Before changing a public contract — a pipeline stage, the host ABI, the runtime, the JavaScript harness, the embedded standard library — trace it to its consumers.
