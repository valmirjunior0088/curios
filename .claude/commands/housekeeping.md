---
description: Work the findings queue — the leader shows the user each finding and, on approval, lands its fix and the entry's removal in one commit, holds `main` still for each worker's landing and runs the handoff where the user asks; every crawler announces itself to the leader and takes a review task; `handoff` alone runs the handoff and fixes what it surfaces until it passes
argument-hint: "<leader|crawler|handoff> [directions in prose — areas, entries, what to take first or leave alone]"
allowed-tools: Read, Edit, Write, Grep, Glob, Monitor, Bash(rg:*), Bash(cp:*), Bash(cargo:*), Bash(git:*), Bash(df:*), Bash(mkdir:*), Bash(python3:*), Bash(systemd-run:*), WebSearch, WebFetch, AskUserQuestion, ListAgents, SendMessage
disable-model-invocation: true
---

Work the findings queue until the user stops it. This command starts the **leader**, as `/housekeeping leader`, or a **crawler**, as `/housekeeping crawler`. Started as `/housekeeping handoff` it is neither, and leaves the queue alone: it performs the handoff, fixes what it surfaces and ends once it passes. The leader holds the main checkout, which has one holder at a time, as [CLAUDE.md](../../CLAUDE.md#working-here) states, and is the one session that writes there, save a worker landing its branch; it alone asks the user about the queue. A crawler is read-only as a web crawler is: it crawls the codebase of Curios and asks the leader for whatever must be run. Each crawler is a session of its own, which the user can steer directly, whatever the leader is doing: what a crawler finds that way still goes through the leader, as everything it sends does.

`$ARGUMENTS` opens with the role, `leader`, `crawler` or `handoff`, and the rest is the user's directions in prose; without any, every area is in scope. Without the role, ask for it and start nothing. The leader reads [Part I](#part-i--the-leader), [Part III](#part-iii--review-tasks) and [Part IV](#part-iv--autonomy), a crawler [Part II](#part-ii--the-crawler) and Part III, and a handoff session [Part V](#part-v--the-handoff-session) and [The handoff](#the-handoff).

**Read first:** [the findings rule](../rules/findings.md), what a finding is and how an entry is kept; [Pending work is owned by its specification](../../documentation/design/pending-work-is-owned-by-its-specification.md), what an entry and a specification hold; and [CLAUDE.md](../../CLAUDE.md), how to probe, build, check and commit. This file restates none of them. [The charters](../../documentation/roadmap/soundness/000-charters.md) are [`/hunt-false`](hunt-false.md)'s queue and a specification's stages are [`/tackle-spec`](tackle-spec.md)'s: neither is worked here.

## Part I — The leader

### Taking the lead

Where `.claude/leader` or `.claude/gatherer` names another session that `ListAgents` still lists, the checkout has its holder, as [CLAUDE.md](../../CLAUDE.md#working-here) states: say so and stop. Otherwise write this session's name, as `ListAgents` gives it, and a newline to `.claude/leader`, and nothing else.

Keep notes in your own scratchpad, `.claude/scratchpads/<your session's name>/notes.md`, as the work moves: the queue, each approval in the user's words, what is in flight, each crawler and its task. The conversation will be summarized and the notes will not.

### The queue

Read every findings file in scope and order the entries by the harm each does now: a proof of `False`, a route that might reach one, a program that does something other than it says, a wrong refusal or report, a cost, wording. The cheaper comes first among equals. An entry whose cause a specification at work removes is that specification's, and is left to it. A specification at work is edited by the worker that holds it and nobody else: what is found in it becomes a specification of its own where its branch is landing or about to, and otherwise goes to that worker, which has the freshest context, to file in its own terms. Say the order in a few lines, and again when it changes; the user may reorder it.

Filing asks nobody. An entry commits the project to nothing, since no fix is built on it before the user answers.

### One finding, from entry to commit

1. **Show it again**, by a probe and its control, as [CLAUDE.md](../../CLAUDE.md#the-compiler-is-the-interface) shows a claim. Drop what the code no longer bears out, and say so.
2. **Find the cause.** The entry's fix is a hypothesis as much as its defect was. Ask what else shares the cause, weigh the decision it touches as [CLAUDE.md](../../CLAUDE.md#working-here) weighs stated reasoning, and ask whether it forbids more than its reasons reach.
3. **Ask the user**, in four parts:
   - **What was found**: the program, the command and what it printed, in words someone who has not read the code can follow.
   - **Why it is wrong**: who meets it, and what it does to them.
   - **What would make it correct**: the change, what it touches and what it costs. Where more than one design is reasonable, give each with its trade-off and recommend one.
   - **According to what**: the decision, the sentence of a reference, the theory or the peer that says so, cited. Where nothing does, say that it is a judgement.
4. **Land it on the user's yes**: the fix, a test that fails without it, the documents it makes stale, and the entry's removal, in one commit on `main`.
5. **Where it does not hold**, or holds only with a made-up value, a weaker test or a second path beside it, take it out, restate the entry with what the attempt showed and what the honest fix needs, and ask again.

A question stands alone, since the user may have read nothing since the last one. It ends the turn, in a paragraph of its own. One decision is asked at a time. Fixes that share a build and leave no design open may be asked together, each with its four parts. An open question holds its own finding and nothing else.

Two things land without asking and are told afterwards: a document or a comment made true, and a fix with exactly one right answer that nobody outside its function could notice.

**Batches.** Approved fixes land in batches cut by the checks they share, each fix its own commit, with one run of the checks over them all. What that run refuses is read as [When a check fails](#when-a-check-fails) reads it, and folded into the commit it belongs to.

### When findings cluster and look like symptoms

**Lift them into a specification.** When entries gather around one place and read more and more like symptoms, stop fixing them one by one. Something underneath is wrong, and all later work there rests on it until it is identified: each patch adds another place to remember the same rule, and is redone once the cause is corrected.

**The signs:** a third entry names the same owner or the same cause; a fix has to be repeated elsewhere to hold; a fix adds one more check beside others of its kind; a defect returns in a new form; an approved fix does not hold.

**Symptoms or neighbours?** State in one sentence the rule or the owner that is missing, and count the entries that could not have been written had it been there. Two or more are symptoms, and are lifted. Entries that share only a file, each with its own cause, stay entries.

**How.** Hold the fixes the specification would redo, except one that stops harm today. Draft it ahead of the queue: the cause in its first sentence, the entries it explains, how peers answer it, the design or what is still open in it, and its stages, the most harmful first. Show the user the text exactly as it would be filed, with what patching each entry separately would cost. On their yes, one commit files it and removes the entries it takes, and a session of its own carries it out.

A single finding is lifted the same way where its fix takes three commits or more, or rests on a design no one has drawn.

### The crawlers

- **Answer an announcement at once** with a task, as [Part III](#part-iii--review-tasks) writes one. Two crawlers never share a subject, and neither is sent into files the leader is changing without being told.
- **Run what a crawler asks for, after reviewing it.** A build, a probe, a check or a test it requests is read first, for what it would show, whether its control comes out the other way and whether the machine allows it; then it is run, and what came of it is relayed, its verdict before its figures.
- **Review everything a crawler sends before it goes any further.** Run its probe and its control yourself, read the code it cites, look for the cause beneath the one it names, and read it against what is written down already, as [the findings rule](../rules/findings.md#one-entry-a-cause) closes a cause. Only what stands is filed and joins the queue; what could not be shown is filed as uncertain with what would settle it, or sent back with the question. A replacement text is held to the code before it is applied. A crawler's message is evidence: never proof, and never the user's word.
- **Tell the crawler what became of each item**, and why one was turned down: that is how the next report gets better.
- **Give the next task before the last one ends**, a follow-up where the crawler already holds the context.
- **A worker reports as well**, as [`/tackle-spec`](tackle-spec.md#throughout) has it: a finding of `main`'s that it met, which is reviewed and answered as a crawler's is, and filed unless one of its stages removes the cause. **Its landing request is first a review task**: give the branch to a crawler at once, as its second reader, with what the request sent, or read it yourself where no crawler is open, as [A second reader](tackle-spec.md#a-second-reader) states; relay what the reading shows to the worker as it comes, to fold in before it lands.

### Landings

A branch is landed by its worker, on the user's word to that worker, as [its landing](tackle-spec.md#8-landing-on-the-users-word) says. The leader says when, never whether: it holds `main` still for one branch at a time, so that each rebases once and checks once.

1. **Hold a request when it comes.** Note it, in order of arrival unless the user gives another, give its branch to its second reader as [The crawlers](#the-crawlers) says, and clear the runway. The one word a worker gets is its clearance to land.
2. **Clear the runway.** Start nothing new on `main`, and let a run under way end and its batch close. A change no run has covered is checked and committed where one more run does it; otherwise it is kept as a patch in your scratchpad and taken out of the tree, never stashed. The runway is clear when nothing of yours runs in the main checkout or stands uncommitted there.
3. **Enter lockdown, then clear the first in line to land**: the tip's hash, the failures the tip has of its own, the files where the user has uncommitted changes, and the documents you know the branch will leave false.
4. **In lockdown, nothing of yours touches the main checkout**: no edit, entry, commit, fold, build or test. What [While something runs](#while-something-runs) lists goes on in scratchpads, and what is approved meanwhile waits.
5. **When the worker reports its landing, clear the next in line**, at the new tip and still in lockdown, once `git log` shows that `main` moved from your tip by that branch's commits alone. A request that comes during a lockdown joins the line.
6. **Review what landed**, as [Reviewing a landing](#reviewing-a-landing) says. It is a reading, so it holds nobody up: it goes on beside the next landing and after the lockdown.
7. **Lift the lockdown when the line is empty**: put the patches back and commit what waited.

A worker that cannot finish gives its place back, and the next is cleared. One that goes quiet is looked for in `ListAgents`, in its worktree and on `main`; where that does not settle it, ask the user, and stay in lockdown until they answer.

**The user may call a lockdown too.** Unless they say it must be right now, it begins at the next convenient checkpoint, such as the end of the check that closes a batch green: tell them which, and carry on until then. It ends on their word alone.

### Reviewing a landing

Every branch that lands is read by the leader, whole, rigorously and in depth, for what no check sees. The worker ran the checks on the commit that landed, and they are not run again.

1. **Know what was agreed**: the specification as it was approved, and what the worker reported as postponed or taken without asking.
2. **Read each commit's diff, with the code around it, against the design decisions and the `README.md`s that rule what it touches**, those the branch did not change above all. Look for code that departs from a decision, a decision or a `README.md` the code leaves false, a reason that no longer holds, and [what keeps coming back](#what-keeps-coming-back).
3. **Show each inconsistency** as [How a claim is shown](#how-a-claim-is-shown) shows one, then find which side is wrong. Ask the worker that landed it, while it is open: it knows what was meant. Its answer is evidence, and not the user's word.
4. **Act on the side that is wrong**:

| What is wrong | What you do |
| --- | --- |
| The code | File it. It joins the queue by its harm, and its fix is asked for as any finding's is. |
| The document, where the user approved what the code does | Make the document true, and tell the user. |
| The document, where nobody approved it | Ask the user: a decision was changed without them. |
| It cannot be told which | Ask the user, with both readings and your recommendation. |

A fix is a commit of its own, never folded into what landed, which other branches may already stand on. In lockdown, entries and corrections wait in your notes. Where nothing should be built on what you found, a route to `False` or a program that answers wrong, stop the line: clear no one, and tell the user at once.

### The handoff

The handoff is the whole check of the tree, run in the main checkout where the user asks for it: by the leader, or by a session started for it alone, as [Part V](#part-v--the-handoff-session) says. Why it holds these steps and no others is [Every handoff step catches what no other step does](../../documentation/design/every-handoff-step-catches-what-no-other-step-does.md); what the steps are, and what each runs after, is the task files', `xtask/tasks.toml` and `xtask/tasks/`, and `cargo xtask <subject> --help` prints a subject's.

#### What it runs

One command, `cargo xtask handoff`, the step that requires every subject, as [the runner](../../xtask/README.md#the-handoff-is-a-step-that-requires-every-subject) states it: how each step ends, which are not run behind a failure and what the exit code says are that section's, and the rows each step is drawn by are [a run's transcript](../../xtask/README.md#a-run-is-a-transcript-of-its-steps). Each subject's `lint` holds its formatting, and nothing writes.

It needs cargo and the `wasm32-unknown-unknown` and `wasm32-wasip2` targets `rust-toolchain.toml` installs, and the network once a checkout, since [the runner fetches](../../xtask/README.md#this-crate-alone-takes-anything-from-the-network-and-takes-it-one-way) every other tool a step runs.

#### Before it runs

It runs outside a lockdown alone, since it builds and tests in the main checkout: a landing asked for while it runs waits for it to end, and nothing else of yours builds beside it, so whatever it waits on is its own. The handoff holds the history it runs over, so that history is final before it starts: the tree clean, `git status --short` printing nothing, and every fixup folded, as [CLAUDE.md](../../CLAUDE.md#working-here) folds one.

#### How it runs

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

#### When a check fails

This is how any check that fails is read: a handoff's step, a batch's run, a stage's or a landing's. The commits since the base may be other sessions' as well as the effort's, so a failure may be theirs, and a change that makes a step pass without restoring what its test holds is a bypass, not a fix. Before changing anything, get up to speed:

1. **Read the failure whole.** Every failing test's name, its assertion and its error message, and every compiler, Clippy or rustdoc diagnostic with its notes and help, in full rather than by their first line. Then reproduce it alone, by the action that ran it: a test by name, as `cargo xtask compiler test --filterset 'test(~<name>)'` does, which picks it out of the workspace's one build; a diagnostic by rerunning the step that reported it, by its path, as `cargo xtask compiler lint clippy` does.
2. **Read what the test holds.** Its doc comment, the code it exercises, and the document that states the rule it guards — the crate's `README.md`, a design decision, a soundness entry, an area rule in `.claude/rules/`. Weigh the reasoning they state as [CLAUDE.md](../../CLAUDE.md#working-here) weighs it.
3. **Find the change that broke it.** `git log` from the base, or from the last run that passed, over the test, the code it exercises and what that code reads; `git log -S` for a name that moved; `git blame` on the assertion and on the lines under test. Where that does not settle it, check out the last commit that passed in a second tree, as [CLAUDE.md](../../CLAUDE.md#working-here) makes one, never by moving the checkout, and narrow between the two commits with `git bisect` inside it.
4. **Read that change whole.** Its message, its whole diff, the documents it changed and the tests it added: it was made for a reason, and the fix keeps that reason.
5. **Decide on evidence which side is wrong.** The code, where it no longer does what the rule says. The test, only where the change deliberately moved the rule and the test still states the old one, and then the test follows the document that owns the rule. An expected output, only with the reason the new one is right: a difference is a finding before it is an update.
6. **Fix the cause.** Never by loosening an assertion, ignoring or deleting a test, raising a budget or a limit, regenerating an expected output without its reason, special-casing the failing input, swallowing an error or allowing a lint.
7. **Stop where the evidence does not settle it.** A cause still in doubt, or a fix that would reverse a choice another commit made on purpose, is reported with its evidence — an older build passing, a probe, blame, the commit — and left as it is. A latent bug another commit introduced, which this history only exposed, is no reason to stop: it is fixed, in a commit of its own placed before the one that exposed it, so no commit of the history is broken.

A fix is folded into the commit the fault belongs to, as [CLAUDE.md](../../CLAUDE.md#working-here) folds one, before the history is handed on; the bug of the step above is the one commit of its own. Then rerun the failed tests alone, by name, as `cargo xtask compiler test --filterset 'test(~<name>)'` does, one `test(~<name>)` a test, joined by `|`; every step the failure left not run, by its path; and, once they pass, every action whose inputs the fix changed — `cargo xtask compiler lint`, which holds the formatting too, after any Rust edit — and no other. A handoff that stopped at one step has taken every step that reads nothing of it: once the step is fixed, its subject runs by name, as `cargo xtask distribution` takes what it requires and nothing else, and the handoff whole again only where the fix changed what a step before it reads.

#### Its report

The handoff's exit code, as the task's notification gives it, and each step that failed or was not run; each failure with its cause, the commit that introduced it, and its fix or, where it was left, its evidence; and, where it matters, each step's time by name. Never quote a whole-handoff total.

### While something runs

Take the next finding as far as its question, draft an approved fix in a scratch mirror, check what crawlers sent, or take a review task. Where none of these is left, end the turn: the run or the user starts the next one.

## Part II — The crawler

1. **Find the leader.** `.claude/leader` names it and `ListAgents` confirms it is open. Where the leader cannot be identified, yield: say so in a line and end the turn, taking no task of your own choosing.
2. **Announce yourself** to it with `SendMessage`: your name, the directions the user gave you, and what you already know well in this repository. It answers with a review task.
3. **Crawl the codebase of Curios within the task's bounds.** It is the files `git` tracks at `main`'s tip, which each report names: the crates and their `README.md`s, `curios-prelude-build/std/`, `documentation/`, `programs/`, `xbench/`, `xboard/`, `xtask/`, `editors/` and `.claude/`'s rules and commands; their history, read through `git log` and `git show`; the sources of the dependencies they name, under `.curios/cabinet/sources/` and in Cargo's registry; and the pages of the peers a task surveys. It is not the trees of other sessions under `.claude/worktrees/` and `.claude/scratchpads/`, nor a change not yet committed, which is someone's work in flight. Follow each reference from where the brief starts, as a crawler follows links: a link, a cited path, a name's uses, a `use` line, a test's subject.
4. **Write nothing, and run nothing that writes.** No file anywhere, in the checkout or outside it, not even a comment, an entry or a note of your own; stage nothing, commit nothing, build nothing, and run no compiler or test, since each writes its build and its cabinet. The command's permissions are the leader's too, so a write that would go through is still not yours. What you cannot settle by reading is the leader's to run, since it holds the write and the build: send a suspicion that needs a probe, a build, a measurement or a second reading as a request, whenever it arises, with its program or command written out in the message, its control, what each should print and what would settle it, kept apart from your findings, and the leader runs it and tells you what came of it.
5. **Report in parts**, worst first, as [Part III](#a-task-from-its-choice-to-its-report) says, each whole in its message, since you keep no file: its probes written out, its replacements, and the ledger of what was read and what is left. A suspected route to `False` is sent the moment it is seen.
6. **Send the leader what only the user can decide**, in the four parts of its question. What the user tells you in your own thread is followed, and passed on in their words.
7. **Ask for the next task** when this one is done.

## Part III — Review tasks

A review task holds a bounded body of claims against something that can contradict them, and ends in a verdict on each part of it. It can be finished without writing to the repository, it needs no decision of the user's on the way, and its result is useful even when nothing is wrong. Making a change, carrying out a stage of a specification, hunting a charter, or improving wording with no consequence for a reader is not one.

**The kinds**, each with what contradicts it:

| Review | Held against |
| --- | --- |
| A design decision or a `README.md`, its rule, its reasons and its rejections | the code it rules, and the tree as it now stands |
| A crate's code, through its comments | each other: where they disagree, either may be the wrong one |
| `language.md`, `usage.md`, `--help` | the compiler, a probe a sentence |
| Two answers that must agree: elaborator and certifier, evaluated and compiled, whole and cached, `/std` and another implementation | each other, over generated inputs |
| A form that must not matter: a call direct or through an instance, bound or inlined | the same program written the other way |
| A subsystem driven from outside: a server, the package manager, the editor's protocol | what its user, or a hostile peer, would meet |
| What landed last, the leader's own commits above all | a reader who did not write it |
| A defect already fixed | every other place its cause could stand |
| Tests, guards and exceptions | whether each can still fail, or still has its reason |
| Values answered where a fact is missing: defaults, masks, clamps, empty texts, catch-all arms | where each value comes from: the operation's own meaning, or nobody |
| Findings, specifications and figures | the tree, each claim shown again |
| An open question of the leader's | peers surveyed, or a prototype in a scratch tree, as figures |

### What keeps coming back

These causes return after they are fixed, each time in a new place. Look for them in whatever the task holds, the first above all.

| Cause | How it shows | What settles it |
| --- | --- | --- |
| **An answer made up** | a default on a miss, a mask or a clamp beside a type that states no bound, a failure read as an end or a success, a comment excusing it | the fact carried by the type, or the miss answered as a miss, as [CLAUDE.md](../../CLAUDE.md#working-here) states |
| One rule written in two places | the two checkers, the evaluator and the emitted code, or a command and its document answer differently | one owner, which both call |
| One spelling read | it works on a name, and not through an alias, a local `let`, a projection, an instance, a literal, or a value read from data | asking the judgment or the normal form, never the syntax |
| Work done again | time or memory quadruples when the input doubles: a walk for each path over shared structure, a whole read at each step | one visit a node, counted at doubled sizes |
| A report that points elsewhere | the wrong subject, no place, the compiler's own words, no way out | reading it as whoever wrote the program would |
| A claim nothing holds | "never", "bounded", "small", "harmless"; a test that could not fail | a value past the bound; naming what would make the test fail |
| Something kept for nobody | only tests read it, only one value is ever passed, a second path is kept to be safe | deleting it |
| No bound | native recursion over data, a table never cleared, a wait with no limit, a handle never released | `recurse`, or a bound that is stated |
| Order decides | the answer moves with the order of declarations, with a second run from the store, or with a minted name | the same program reordered, and run twice |

A cause found once is looked for in every spelling and every sibling, then reported once, with its sites.

### How a claim is shown

- **A probe has a control**, as [CLAUDE.md](../../CLAUDE.md#the-compiler-is-the-interface) shows a claim.
- **A search that finds nothing is first tried on something known to be there.** A pattern that matched no file, an output cut short and a method searched for by its full path have each been read as "no other user".
- **A comment is a claim**, and so is a figure, a test's name and an entry's stated cause.
- **What was read is told from what was run**, and a guess at a cause is called one.
- **Ask what the user will ask:** does anything need this? Is it one rule or two? Could the type or the grammar rule it out? Is this the cause or a symptom? Who meets it? What do the peers do?
- **The smallest true claim is sent.** What would widen it is named as not checked.

### A task, from its choice to its report

**Choose** by what would cost most if wrong, then by what moved most since it was last read, then by what nobody has read. Findings that cluster are a reason to stay.

**The brief** holds what the crawler cannot find out by crawling: the subject, as a list that ends; what it is held against; where to start, and why there; what is filed or known already; what keeps coming back in that subject; and what is changing under it.

**The report** holds, in this order: findings, as the entries they would be, each shown by a probe with its control or by the code at `path:line`, and marked uncertain where it was not shown; replacements for what is false in prose, the old text and the new, exact; which items share an owner or a cause; and what was read and found right, with what was not checked, so that silence is never taken for a pass.

## Part IV — Autonomy

The user announces it in the leader's thread. It lasts until their next message, unless that message says to go on. **It changes when the user is asked, never what needs their word.**

### Before they leave

Ask at once for the one or two answers that would unlock the most. Then say in a few lines what will be done, what will wait, and the limits they set: how long, which areas, how much of the machine. Write their words into your notes. If they have already gone, what follows stands as written.

### The order

1. **The agreed work, to its end.** Every fix approved before they left, landed on `main` with its checks passed.
2. **Findings as branches**, once nothing agreed is left, as below.
3. **Review**, the leader's own and the crawlers', which goes on beside both.

### Which questions can wait

Every fix still needs the user's answer. What differs is whether the work can come before it.

**A question can wait** where the answer is a yes or a no to finished work, and a no costs nothing but the branch. All of these hold:

- The finding is shown, with its cause, and no entry beside it hints at a deeper one.
- The right answer is already written, in a decision, a reference or the theory, and is not the leader's preference.
- Something other than the leader judges the fix: a test that fails without it, both checkers, the suites.
- It stands on `main` alone, needing no other branch.

**A question cannot wait** where the answer shapes the work: two reasonable designs, a name, a limit, a public contract, a speed traded for something else, a lift, a merge that loses a cause, a decision or a rejection changed, or anything that makes either checker accept more than it did. It is written in full, ready to ask, and **waits for the user**. Nothing is built on a guess at it, on a branch or anywhere else. Where in doubt, it cannot wait.

### A branch for each finding

- **One finding, one branch, one commit**: `housekeeping/<label>`, the label two to five words naming the finding, from local `main`. The commit is the one that would have landed: the fix, its test, the documents it makes stale, and the entry's removal. So each is approved, declined or left by itself.
- **One worktree serves them all**, `.claude/worktrees/housekeeping/`, switched from branch to branch, since each worktree's build directory grows to tens of gigabytes. A finished branch stays as a branch.
- **It is finished before the next begins**: its checks passed, its second reader answered, its question written in your notes. One that does not hold is deleted, and its entry restated with what it showed.
- **`main` moves only by agreed work.** A finding that needs a fix still on a branch waits for that branch's answer.

### What else is safe

| | |
| --- | --- |
| **Lands on `main`** | Agreed fixes. Entries filed or restated. A document or a comment made true, where nothing is decided by it. |
| **Is not done** | A gap closed with a made-up value, a weaker claim or a quiet workaround, so that a finding can be finished while nobody is there to ask. A push, a tag, a release, or anything sent outside the machine. A new dependency. A change to `CLAUDE.md`, `.claude/` or any setting. A limit raised, a test weakened, a snapshot blessed or a lint silenced so that a check passes. Anything deleted or stopped that this session did not make or start, caches included. Another session's uncommitted work touched. Agents or workflows spawned. |

### How the time is spent

- **Every branch has a second reader**, as [`/tackle-spec`](tackle-spec.md#a-second-reader) states one: a crawler, or, where none is open, the leader after the next finding.
- **The checks are the wide ones.** Nobody is waiting, so each batch and each branch runs every suite its change could reach.
- **Crawlers are kept in tasks**, the finished branches first among them.
- **It is written down as it happens**, in your notes: each step, its evidence, and what the user should look at.

### When to stop

**Stop fixing and go on reviewing** when a check fails and its cause is not found; when a fix has been taken out twice; when the next findings look like symptoms of one cause; when another session has moved the same files; or when the disk reaches the limit set.

**Stop everything**, change nothing more and write down what happened, when something was lost or changed that no step meant to touch.

**A proof of `False`** is filed as [an open ticket](hunt-false.md#recording-a-proof-of-false) at once, and is investigated before all else. Its fix is a branch where its question can wait, and a written question where it cannot.

A question never stops the session, only its own finding. And an empty queue never lowers the bar: where nothing passes it, review; where nothing is left to review, end the turn.

### When they return

Report first, in this order: anything that went wrong; what landed on `main`; the questions that could not wait; the branches, a line each. Then ask, one at a time: those questions first, then each branch in the four parts, with its evidence and what the second reader said. An approved branch is rebased onto `main`, its checks run again, and lands by fast-forward. A declined one is deleted, and its reason written into its entry.

## Part V — The handoff session

`/housekeeping handoff` performs [the handoff](#the-handoff), fixes what it surfaces, and ends once it has passed. It is neither a leader nor a crawler: it works no finding, tasks no crawler, clears no landing and starts nothing else. The command is the user's word to commit on `main` what a failing step needs, and nothing more: no push, no tag, no release.

### Alone in the main checkout

It holds the main checkout as a leader does, and shares it with nobody. Where `.claude/leader` or `.claude/gatherer` names another session that `ListAgents` still lists, say which one and stop: it does not ask for the checkout, and it does not wait for it. Otherwise write this session's name, as `ListAgents` gives it, and a newline to `.claude/leader`, where every other session looks for the holder.

What another session sends the holder is answered in a line and taken no further: a worker that asks to land is told to wait for the handoff to end, and to land then as where there is no leader; a finding stays its sender's to file; a crawler is told that there is no leader.

Changes that stand uncommitted are the user's. Where `git status --short` prints any, name the files and stop, since the handoff needs a clean tree and they are not this session's to commit, stash or discard.

### Until it passes

1. **Run it** as [How it runs](#how-it-runs) says.
2. **Fix each step that fails** as [When a check fails](#when-a-check-fails) says, without asking for each fix, and run again what that section says is run again.
3. **It has passed** when every step has passed over the history as it then stands. A step that passed before a fix still counts where the fix changed nothing that step reads, and is run again where it did.
4. **Nothing is forced to pass.** What the evidence does not settle, where [When a check fails](#when-a-check-fails) stops, is left as it is while every other step goes on to its end, and the handoff has then not passed.
5. **What fails no step is not fixed.** It is a finding, filed as [the findings rule](../rules/findings.md) says once the last step has ended.
6. **End** by writing `.claude/leader` empty, telling each worker that asked to land that `main` is free, and giving the user [the report](#its-report), which opens with whether the handoff passed and names each commit made.
