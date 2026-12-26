# A project somebody else wrote reaches no further than itself

**A bug.** A project chooses what is believed, what a command says and what is fetched, and one of those choices reaches past the project: a dependency's address may be a file of this machine.

**Its next step is a delivery**, stage 5. It waits on nothing.

## Who is protected, and from what

Somebody else wrote the project, or a package it depends on: its files, its links, its manifests and, where it was cloned with one, its `.curios/`. The user checks it, formats it, builds it, documents it, opens it in an editor or fetches what it depends on, and has not run its program or its tests.

Out of this are:

- **What a program does once it is run**, by `run` or by `test`, which is all its user can do.
- **How long a project's own checking takes.** `--budget` is given to each declaration anew, so a file of many heavy ones takes as long as its author likes.
- **What an editor writes.** The server answers with edits, and an editor that formats as it saves writes where its own file leads.
- **Another user of the same machine.**

## The rule

**A project is followed inside itself, and the user wherever they point**, as [the decision of that name](../../design/tooling/a-project-is-followed-inside-itself-and-the-user-wherever-they-point.md) states. What is written, read, served, believed and shown is held to it. The stage below holds the rest: what is fetched.

## What is wrong today

Shown on 2026-12-22 with the compiler built from `d740e849a`, unless a line says it was read.

- **A dependency's row is fetched as if the user had written it.** Its address may be a file or a device of this machine. `curl` reads `[1-3]` in one as three requests. By reading: no line says where a fetch goes, so a password `git` asks for is asked for nobody knows whom; and the user's own row for the same hash does not come first, so a dependency's bad address cannot be mended from the project.

## Decided

- **A delivered package's row is fetched over a network**: `https`, `http`, `ssh` or `git` for a package, `https` or `http` for a module. The row's text is judged, before anything runs, and never what the user's `git` makes of it: a mirror they configured is their word. `GIT_PROTOCOL_FROM_USER` is not used, since it passes a file for whoever set `protocol.file.allow` and refuses that mirror.
- **An address is shown as its fetch begins, without what stands before its `@`** where it is `https` or `http`, and a failed fetch shows it the same way: a build's log is kept, and the reader needs the place. A password asked for then stands under the place it is for.

## What stays

- **The rows of the project's own manifests** are fetched from wherever they say, a file of this machine included. In a cloned project those are a stranger's rows, but no command can tell a cloned manifest from one the user wrote, and refusing them would take rows that name a file from everybody.
- **A delivery's size and time**, for the reasons [the decision on pins](../../../curios-package/README.md#a-pin-is-derived-by-one-command-and-checked-everywhere-else) gives.
- **What `git` and `ssh` ask**, a password, an unknown host's key or a passphrase.
- **What `wonder` answers on standard output** is written as it is, a dependency's documentation included, since programs read it.

## Stages

5. **A stranger's address is asked of a network, and shown.** `curl` takes `--globoff`; a delivered package's row that names no network is refused before anything runs; the project's own rows are fetched before a delivered package's; and each fetch is told beside its address. Check: a delivered `file://` row refused, whatever `protocol.file.allow` says, and the user's own accepted; a mirror by `insteadOf` delivers; a row the project pins at another address is taken from there; an address that holds a pattern names one module; and an address that holds a token is shown without it.

## Rejected

- **Refusing addresses of the local network** in a delivered row, which cuts off a company's own registry, and which a name that resolves there gets past.
- **Asking for no password for a delivered row.** What the user types is their own word, `ssh` and graphical password programs would go on asking, and the address shown says who asks.

## Retirement

The stage takes its rule to its owner as it lands: its part of the decision, the reference and `curios-package`'s README. With stage 5 landed, the specification is deleted.
