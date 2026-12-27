---
description: Run the handoff, the whole check of the tree, alone in the main checkout, and fix what it surfaces until every step passes
argument-hint: "[optional — directions in prose, such as what to leave alone]"
allowed-tools: Read, Edit, Write, Grep, Glob, Monitor, Bash(rg:*), Bash(cp:*), Bash(cargo:*), Bash(git:*), Bash(df:*), Bash(mkdir:*), Bash(python3:*), Bash(systemd-run:*), ListAgents, SendMessage
disable-model-invocation: true
---

Run the handoff, the whole check of the tree, fix what it surfaces, and end once it has passed. The session it is run in does nothing else: it works no finding, tasks no crawler and clears no landing. The command is the user's word to commit on `main` what a failing step needs, and nothing more: no push, no tag, no release. `$ARGUMENTS` is the user's directions in prose, if any.

Why it holds these steps and no others is [Every handoff step catches what no other step does](../../documentation/design/every-handoff-step-catches-what-no-other-step-does.md); what the steps are, and what each runs after, is the task files', `xtask/tasks.toml` and `xtask/tasks/`, and `cargo xtask <subject> --help` prints a subject's.

**Read first:** [CLAUDE.md](../../CLAUDE.md), how to probe, build, check and commit; and [the findings rule](../rules/findings.md), what a finding is and how an entry is kept. This file restates neither.

## Alone in the main checkout

The session holds the main checkout, which has one holder at a time, as [CLAUDE.md](../../CLAUDE.md#working-here) states, and shares it with nobody. Where `.claude/leader` or `.claude/gatherer` names another session that `ListAgents` still lists, say which one and stop: it does not ask for the checkout, and it does not wait for it. Otherwise write this session's name, as `ListAgents` gives it, and a newline to `.claude/leader`, where every other session looks for the holder.

What another session sends the holder is answered in a line and taken no further: a worker that asks to land is told to wait for the handoff to end, and to land then as where there is no leader; a finding stays its sender's to file; a crawler is told that there is no leader.

Changes that stand uncommitted are the user's. Where `git status --short` prints any, name the files and stop, since the handoff needs a clean tree and they are not this session's to commit, stash or discard.

## What it runs

One command, `cargo xtask handoff`, the step that requires every subject, as [the runner](../../xtask/README.md#the-handoff-is-a-step-that-requires-every-subject) states it: how each step ends, which are not run behind a failure and what the exit code says are that section's, and the rows each step is drawn by are [a run's transcript](../../xtask/README.md#a-run-is-a-transcript-of-its-steps). Each subject's `lint` holds its formatting, and nothing writes.

It needs cargo and the `wasm32-unknown-unknown` and `wasm32-wasip2` targets `rust-toolchain.toml` installs, and the network once a checkout, since [the runner fetches](../../xtask/README.md#this-crate-alone-takes-anything-from-the-network-and-takes-it-one-way) every other tool a step runs.

## Before it runs

Nothing lands while it runs, since it builds and tests in the main checkout: a landing asked for meanwhile waits for it to end. Nothing else of yours builds beside it, so whatever it waits on is its own. The handoff holds the history it runs over, so that history is final before it starts: the tree clean, `git status --short` printing nothing, and every fixup folded, as [CLAUDE.md](../../CLAUDE.md#working-here) folds one.

## How it runs

It runs as [CLAUDE.md](../../CLAUDE.md#build-and-check) runs a long command, inside a scope that caps what the handoff's changed code may hold, `systemd-run --user --scope -q -p MemoryMax=24G -p MemorySwapMax=0 cargo xtask handoff`, so a run that outgrows it ends rather than taking the machine. Standard error is where it writes each step's row, in the file the harness names at the launch, `<output>` below, where the user can watch the run.

Beside it, one monitor reports each step as it ends: an event for each row of that file a step ends on, `` === `<step>`: … ``, whether it ran or not, in order, and an exit once the handoff's process is gone. It is armed at the longest deadline a monitor takes, and armed again at its expiry while the handoff runs on, starting past the lines it already reported:

```sh
lines='^=== `'
seen=$(grep -cE "$lines" <output> 2>/dev/null || true)
seen=${seen:-0}
while true; do
  running=$(pgrep -f 'xtask handoff' > /dev/null && echo yes || echo no)
  n=$(grep -cE "$lines" <output> 2>/dev/null || true)
  n=${n:-0}
  if [ "$n" -gt "$seen" ]; then
    grep -E "$lines" <output> | sed -n "$((seen+1)),${n}p"
    seen=$n
  fi
  [ "$running" = no ] && break
  sleep 2
done
```

The process is looked for before the file is read, so the lines a handoff writes as it exits are reported before the monitor stops.

Do other work between events. A step that fails is read as its event arrives and fixed then, as the next section says, while the steps that read nothing of it run on: the fix and its reruns wait only for the failed step to end, since a rebuild under a step still running overwrites what it launches, and the handoff is never stopped for one. The whole file is read once the handoff has exited.

## Until it passes

1. **Run it** as [How it runs](#how-it-runs) says.
2. **Fix each step that fails** as [When a check fails](#when-a-check-fails) says, without asking for each fix, and run again what that section says is run again.
3. **It has passed** when every step has passed over the history as it then stands. A step that passed before a fix still counts where the fix changed nothing that step reads, and is run again where it did.
4. **Nothing is forced to pass.** What the evidence does not settle, where [When a check fails](#when-a-check-fails) stops, is left as it is while every other step goes on to its end, and the handoff has then not passed.
5. **What fails no step is not fixed.** It is a finding, filed as [the findings rule](../rules/findings.md) says once the last step has ended.
6. **End** by writing `.claude/leader` empty, telling each worker that asked to land that `main` is free, and giving the user [the report](#its-report), which opens with whether the handoff passed and names each commit made.

## When a check fails

This is how any check that fails is read: a handoff's step, a batch's run, a stage's or a landing's. The commits since the base may be other sessions' as well as the effort's, so a failure may be theirs, and a change that makes a step pass without restoring what its test holds is a bypass, not a fix. Before changing anything, get up to speed:

1. **Read the failure whole.** Every failing test's name, its assertion and its error message, and every compiler, Clippy or rustdoc diagnostic with its notes and help, in full rather than by their first line. Then reproduce it alone, by the action that ran it: a test by name, as `cargo xtask compiler test --filterset 'test(~<name>)'` does, which picks it out of the workspace's one build; a diagnostic by rerunning the step that reported it, by its path, as `cargo xtask compiler lint clippy` does.
2. **Read what the test holds.** Its doc comment, the code it exercises, and the document that states the rule it guards — the crate's `README.md`, a design decision, a soundness entry, an area rule in `.claude/rules/`. Weigh the reasoning they state as [CLAUDE.md](../../CLAUDE.md#working-here) weighs it.
3. **Find the change that broke it.** `git log` from the base, or from the last run that passed, over the test, the code it exercises and what that code reads; `git log -S` for a name that moved; `git blame` on the assertion and on the lines under test. Where that does not settle it, check out the last commit that passed in a second tree, as [CLAUDE.md](../../CLAUDE.md#working-here) makes one, never by moving the checkout, and narrow between the two commits with `git bisect` inside it.
4. **Read that change whole.** Its message, its whole diff, the documents it changed and the tests it added: it was made for a reason, and the fix keeps that reason.
5. **Decide on evidence which side is wrong.** The code, where it no longer does what the rule says. The test, only where the change deliberately moved the rule and the test still states the old one, and then the test follows the document that owns the rule. An expected output, only with the reason the new one is right: a difference is a finding before it is an update.
6. **Fix the cause.** Never by loosening an assertion, ignoring or deleting a test, raising a budget or a limit, regenerating an expected output without its reason, special-casing the failing input, swallowing an error or allowing a lint.
7. **Stop where the evidence does not settle it.** A cause still in doubt, or a fix that would reverse a choice another commit made on purpose, is reported with its evidence — an older build passing, a probe, blame, the commit — and left as it is. A latent bug another commit introduced, which this history only exposed, is no reason to stop: it is fixed, in a commit of its own placed before the one that exposed it, so no commit of the history is broken.

A fix is folded into the commit the fault belongs to, as [CLAUDE.md](../../CLAUDE.md#working-here) folds one, before the history is handed on; the bug of the step above is the one commit of its own. Then rerun the failed tests alone, by name, as `cargo xtask compiler test --filterset 'test(~<name>)'` does, one `test(~<name>)` a test, joined by `|`; every step the failure left not run, by its path; and, once they pass, every action whose inputs the fix changed — `cargo xtask compiler lint`, which holds the formatting too, after any Rust edit — and no other. A handoff that stopped at one step has taken every step that reads nothing of it: once the step is fixed, its subject runs by name, as `cargo xtask distribution` takes what it requires and nothing else, and the handoff whole again only where the fix changed what a step before it reads.

## Its report

The handoff's exit code, as the task's notification gives it, and each step that failed or was not run; each failure with its cause, the commit that introduced it, and its fix or, where it was left, its evidence; and, where it matters, each step's time by name. Never quote a whole-handoff total.
