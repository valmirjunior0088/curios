---
description: Take one specification from investigation to retirement in a worktree of its own — the most urgent that can run beside the other sessions, where none is named — and land it on the user's word
argument-hint: "[optional — a specification to take, as `area/nnn`, or directions in prose]"
allowed-tools: Read, Edit, Write, Grep, Glob, Monitor, Bash(rg:*), Bash(git:*), Bash(cargo:*), Bash(cp:*), Bash(mkdir:*), Bash(python3:*), Bash(systemd-run:*), Bash(df:*), Bash(du:*), WebSearch, WebFetch, AskUserQuestion, EnterWorktree, ExitWorktree, EnterPlanMode, ExitPlanMode, ListAgents, SendMessage
disable-model-invocation: true
---

Take one specification of the roadmap from investigation to retirement, in a worktree of its own. This command starts a **worker**: it writes in its own worktree alone, sends the leader what `main` has too, and lands its branch when the leader answers that the way is clear. `$ARGUMENTS` names it or gives directions in prose. The command is the user's ask to commit on its branch, a stage at a time; the work stops after the retirement and lands only on the user's word, which they may give ahead.

No step is skipped, whatever the specification's size:

1. The specification, picked or given.
2. The worktree.
3. The investigation, until the design is settled.
4. The plan: the specification as it will read and the effort, approved together.
5. The effort, stage by stage.
6. The retirement, the specification's checks shown first.
7. A stop just before the final run of the checks.
8. The landing, on the user's word, the branch read by a second reader while it waits.

**Read first:** [Pending work is owned by its specification](../../documentation/design/pending-work-is-owned-by-its-specification.md), what a specification holds and how one is numbered, refined and retired; [the findings rule](../rules/findings.md), what a finding is and how one is filed; and [CLAUDE.md](../../CLAUDE.md), how to probe, build, check and commit. This file restates none of them.

## Throughout

- **Say where the work is**, at each step and after each stage's commit, in a few lines that read cold: which stage of how many landed, what is left, and what the next stop waits for.
- **Keep notes** in the worktree's `.claude/scratchpads/notes.md`: each decision in the user's words, what was taken without asking, the checks still owed. A long effort is summarized many times; this file and the plan come back after a summary, the notes do not. Read them and `git log main..` before going on.
- **Investigate a fork before asking it.** Search the decisions and the touched crates' READMEs for a **Rejected** paragraph that answers it already. Say which answer bears load long-term, why, and what else was considered, so that the user need not ask.
- **Ask at once while the user is in the thread**, each question standing alone. Choices a sentence each can weigh go to `AskUserQuestion`, the recommendation first; it shows no preview, so a draft or a design goes into a reply that ends the turn on its question.
- **Where the user is away, a question holds only what its answer changes.** An open `AskUserQuestion` stops the whole session, so take first whatever does not wait on it: a stage that stands without it, the next one's draft, a second pass over the commits made.
- **What shows outside the branch's own code needs the user's word**: what a program means or is refused, what either checker accepts, a public name, a report's words, a decision or a rejection, a cost traded for something else, the plan's scope. The plan's approval covers any other choice inside it: take the recommendation, in a commit that can be undone alone, and list it in the next report under *Taken without asking*, with what else was possible.
- **A finding that `main` has too goes to the leader**, at whatever step it is met. The leader is alone in the main checkout, so the file that names it is `.claude/leader` at that checkout's root, never in a worktree. Where the file is there and `ListAgents` lists the session, send it the finding: the probe on `main`'s compiler, a control that comes out the other way, the commit it was shown at, and whether a stage here removes its cause, so that nobody fixes it twice. The leader files it, or leaves it to that stage, and the branch does not file it. Where there is no leader, file it yourself on the branch, as [the findings rule](../rules/findings.md#where-a-finding-goes) says: `main`'s findings as much as your own, so that none is lost for want of a leader. What only the branch's own work leaves pending is always filed on the branch, leader or not.
- **When the user says they are leaving**, answer with the questions whose answers unlock the most, the defaults to be applied unless they object, and what will stop the work.

## 1. The specification

Without one named, take the most urgent specification that can run beside the sessions already at work: the first in the roadmap's order, `1nn` before `2nn` before `3nn`, whose files no other session is changing. Those sessions are what `ListAgents` shows and the worktrees `git worktree list` holds, each branch's work read off its own commits against `main`. Name it in a line, with why, and have the user's yes before making the worktree. Where every specification would collide with one of them, say so and yield.

## 2. The worktree

From the main checkout's root, branch from local `main`, never `origin/main`, and bring what is already built or fetched to it, as [CLAUDE.md](../../CLAUDE.md#working-here) brings it to a new tree:

```sh
git worktree add -b <branch> .claude/worktrees/<branch> main
```

The branch is named for the specification's subject. `EnterWorktree` by its `path`: by its name it would branch from `origin/main`.

Inside it the harness refuses a command whose text does not show where it writes. Write every path literally, run `git` from the worktree's root, alone and never with `-C` or `--exec`, and write a script to the scratchpad with `Write`, to be run from there.

Read `df` with each stage's checks: `target` grows without bound. Below 40 GB free, `cargo clean` in the worktree between stages, while nothing of the session's builds; never delete a part of `target` by hand.

## 3. The investigation

Investigate the specification in thorough depth before proposing anything.

- **Show it again.** Every claim it makes of the tree — a defect, a cost, a figure, a missing capability — reproduced with this tree's compiler before it is trusted, by a probe and its control, as [CLAUDE.md](../../CLAUDE.md#the-compiler-is-the-interface) shows a claim; a claim the tree no longer bears out is said so.

- **Question its frame.** Read the decisions it cites, their rationale and their rejections, weigh each as [CLAUDE.md](../../CLAUDE.md#working-here) weighs stated reasoning, and ask whether a revised rule would serve the language better and let the code be written more plainly.

- **Survey the peers**, cited: what each does and why, as a ledger of what Curios should adopt and what it should avoid, and where its own checkers, rules and what it already holds open a way no peer has.

- **Try first what would undo the plan**: the one claim the design rests on, prototyped in a second tree before a plan is built over it.

- **Weigh a rewrite from the headline.** A specification's body freezes an early reading of the problem; its headline is the commitment. Say whether it should be rewritten from its headline alone, taking at every turn the approach, solution, refactor or rework that bears load long-term on the codebase — the robust, principled, consistent, coherent, cohesive one: the Curios one.

- **Sort the findings it meets**, and keep to the plan. Ask of each whether the work already planned removes its cause.
  - **It does:** it is not filed. Name it as a site of that stage and run its probe again when the stage lands: file it then only if it still stands, or where the stage is dropped.
  - **It does not:** it is sent or filed, as [Throughout](#throughout) says, with its probe, for a second opinion, however easy it looks.
  - **It becomes a stage** only where a claim of the specification cannot hold without it, or where the user says so.

  Where it is not clear which, put it to the user with the plan.

The design is settled in conversation: while the user is still weighing it, go on investigating with them and stay out of plan mode. Where two commits or fewer remain, or nothing worth doing, say so, and propose to do it here and retire the specification, or to drop it.

## 4. The plan

Enter plan mode and present two halves for one approval:

- **The specification as it will read**, rewritten or refined, opening on what changed and why. The approval commits it on the branch, before any code.
- **The effort**: its stages, each a commit or a few, in the order they rest on one another, and beside them the findings met: which a stage removes, and which were sent or filed. Each stage names the claim of the specification it serves, the probe or test that will show it done, and what would stop it; every claim has a stage or is named as left out and filed.

Ask every fork the plan leaves open at once, and state the defaults the work will apply. Where the effort looks longer than a day, say after which stages the branch leaves `main` whole and could land part-way, and let the user choose. While the plan is presented, a remark of the user's is an edit to it: fold it in and present the plan again. Only the plan's approval starts the work.

## 5. The effort

Run the stages back to back, committing each as it lands, and stop only where something falls outside what was agreed: a fork that is the user's, a behaviour nobody expected, two oracles disagreeing.

- **Rehearse the stages to come while a check runs.** Builds queue, and writing does not. Write the next stage, and the one after it, with their tests and documents, in a second tree at the branch's tip, made as [CLAUDE.md](../../CLAUDE.md#working-here) makes one, its `git` run from its own root. Nothing lands from there: what a rehearsal leaves is the scripts that make the change again on the branch.
  - **Keep each stage as scripts or patches in the worktree's scratchpad**, since the second tree may be deleted at any moment. A script takes the tree's root as its argument, and stops where the text it replaces is not there. The notes hold the order they run in, and how far each was tried: written, applied or built.
  - **Build there once the branch's own run is over**, never beside it, and run the programs the stages are to answer. Mend the script for what it refuses.
  - **Put a stage on the branch from its scripts** when the one before has passed its checks. Read its diff, and run its own checks: a rehearsal's build stands for none of them.
  - **Where the branch's tip changes**, by a mended stage or a fold, move the second tree to it, run the scripts again, and read again what they rested on.
  - **Report what is rehearsed together**, several stages in one reading, so that a remark of the user's moves a draft and not a commit. It holds nothing up. A fork that is theirs is met early this way: bring it at once, and rehearse no further than what stands whichever way they answer.

- **Each stage's checks**, the last's included, are what [CLAUDE.md](../../CLAUDE.md#build-and-check) names between steps for what it touched, with its own tests: one run a stage, over all its commits, never one a commit.

- **What outgrows its stage is postponed, openly.** The signs: the checker asks for a fact that another module, crate or the host would have to state; the honest form changes a public signature, a stored format or a decision; a second attempt has failed; or you are about to write a default, a mask, a second path kept to be safe, or a comment saying why something does no harm. Stop before the stand-in is written, and:
  1. Keep the smaller honest form: the operation answers an `Option`, the case is refused by name, or the function is not offered yet.
  2. Send or file what is missing: where, the program or the type that shows it, what the honest form needs and in whose code, its rough size, and what stands meanwhile.
  3. Say it in the stage's report.

  Postponing is finished work. A stand-in is not, though every test passes. Where the stage's own claim cannot hold without the missing piece, that is a fork: ask whether to widen the stage or to narrow the claim.

- **Read the diff for made-up answers before each commit**: every line it adds with `unwrap_or`, `map_or`, `.ok()`, `_ =>`, `none() =>`, `%`, `min(` or a literal in an arm, and every comment saying that something cannot happen or does no harm. Each is the operation's own meaning, or it goes.

- **Land what is consumed.** What the branch's code uses, and the members of the rule set the change already states, land; the unconsumed rest is written into the roadmap as a finding or a specification of its own.

- **Look for what stopped being accepted.** A retired mechanism may be the only thing accepting a program no test holds. Where a stage retires or moves a lookup, a fallback or a rule, run the programs the documents and comments name through `run -`, and each shape it touches in its other forms — under a `use` member, through an instance, at another carrier — on this compiler and on `main`'s; keep the one that breaks as a test.

- **A landed stage is dropped from the specification**, the stages left keeping their numbers and restated only where the landing moved them.

- **A fixup folds into the commit it belongs to**, over the branch's own base, as [CLAUDE.md](../../CLAUDE.md#working-here) folds one.

- **Rebase onto `main`** on the user's word or a peer session's request, between stages, never mid-stage. Resolve every conflict, search what the branch added for what `main` has since renamed or respelled, restate the hashes it moved as [CLAUDE.md](../../CLAUDE.md#working-here) does, and only then check, once.

## 6. The retirement

When the effort is in place, show each check the specification states holding — its tests passing, its figures retaken where it names them as its own — and only then retire it, as the pending-work decision retires one: delete it and leave its number as a gap, renaming nothing else; fix what linked to it; restate the documents whose rules the effort changed; and file what stays pending as findings or specifications of their own. Its checks wait for the landing, which runs them once, after its rebase.

## 7. Before the landing

Stop and report: the commits, by subject; what the specification became; what was taken without asking; what was filed, and what was sent to the leader; what was left out, defaulted, capped or assumed, each with its entry, or that nothing was; and what the landing has yet to run. Nothing past this point happens without the user's word; where they gave it ahead, go on.

## 8. Landing, on the user's word

A bare "land it" means the checks [CLAUDE.md](../../CLAUDE.md#build-and-check) names before a worktree lands. The handoff is no worker's: it is run in the main checkout where the user asks for it, as [`/run-handoff`](run-handoff.md) says.

### A second reader

The branch is read before it lands by one who did not write it, asked to refute it: given the branch, the commit holding the specification as approved and what was not checked, and not the reasoning behind them, it looks for a program `main` accepts and the branch refuses or answers otherwise, a claim of the specification nothing shows, and a document left false, and for nothing of style. With a leader, the landing request of step 1 asks for it: the leader gives the branch to a crawler, or reads it itself where no crawler is open, and relays what it shows. Without one, the reader is you: once the checks of step 2 are running, re-review the branch as this section states, reading the diff and the specification before your own notes, and say in the report that the re-review was your own. Fold in what it shows before landing. The user's word to land does not wait for the reader.

### Step by step

Steps 1, 2, 3 and 6 depend on whether there is a leader, which [Throughout](#throughout) says how to find.

1. **Make sure `main` stands still** while the branch lands on it.
   - **With a leader:** send it the branch, its commits by subject, the commit holding the specification as approved, what was not checked, and the user's word to land as they wrote it, then wait. It clears you to land only once nothing moves on `main`, with the tip to rebase onto. Until then you hold: do not ask again and do not rebase the branch. Rehearse the rebase instead, as [a stage is rehearsed](#5-the-effort) but without a build: over the tip of the branch that lands ahead of yours, or `main`'s where none does, and again where either moves or yours does. What a script wrote is written again by the script, never merged, and the lines `main` added are read for what it should have reached. Git may fill in a conflict it has seen resolved in any tree of this repository: read each file it says so of, and drop a wrong one by `git rerere forget`.
   - **Without one:** where `.claude/gatherer` names a session `ListAgents` lists, a hunt holds `main`: tell the user, and wait for it to end. Otherwise nobody holds `main`. Write down its tip and what stands uncommitted there, and see in `ListAgents` that no other session is landing.

2. **Rebase onto local `main`, as it was rehearsed, then run the checks**, once, after the rebase and never before it, chained as one tracked run, fixing what they surface in the commits it belongs to. Without a leader, re-review the branch while they run, as [A second reader](#a-second-reader) says.

3. **Look at `main` again** before landing. Where an uncommitted change there touches a file the branch moves, stop and ask the user.
   - **With a leader:** `main` is at the tip you were given. Where it is not, stop and tell the leader.
   - **Without one:** where it moved, rebase again, and check again unless it moved by Markdown alone. Where it moves a second time, stop and tell the user.

4. **Land.** `ExitWorktree`; fast-forward `main` from the main checkout with `git merge --ff-only <branch>`, no merge commit, its uncommitted changes left as they are.

5. **Clean up** what the effort made, and nothing else: give the leader any script that other branches need, `git worktree remove` the worktree and every second tree made beside it, `git branch -d` the branch, delete the temporary folders made outside the repository, and empty the session's own scratchpad under `/tmp`, which is held in memory. Where git refuses, something there is not committed or has not landed: look at it before anything is forced.

6. **Report** the tip before and after, what the checks printed, and which failures are `main`'s; or why the landing cannot go on, where a failure needs the user or more than a fix.
   - **With a leader:** tell the leader at once, since it holds `main` still until you do, and then the user. A landing that could not go on is asked for again when the branch is ready.
   - **Without one:** tell the user.

- Checks that passed on the commit that lands are not run again.
- A failure is read as [When a check fails](run-handoff.md#when-a-check-fails) reads one, and tried alone on `main`'s tip before it is taken for the branch's: one that `main` has too is a finding like any other, sent or filed as [Throughout](#throughout) says, and the branch lands.

The tree is the record of the work: the commits, the specification's retirement and the roadmap say what was done, and nothing else is kept.
