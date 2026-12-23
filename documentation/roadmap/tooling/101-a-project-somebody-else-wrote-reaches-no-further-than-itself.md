# A project somebody else wrote reaches no further than itself

**A bug.** A project chooses what a command writes over, what a page gives away, what is fetched and what is believed, and several of those choices reach past the project: `curios document --output site` in a cloned project writes over a file outside it, and opening one in an editor can take all the memory there is.

**Its next step is a delivery**, stage 1. It waits on nothing.

## Who is protected, and from what

Somebody else wrote the project, or a package it depends on: its files, its links, its manifests and, where it was cloned with one, its `.curios/`. The user checks it, formats it, builds it, documents it, opens it in an editor or fetches what it depends on, and has not run its program or its tests.

Out of this are:

- **What a program does once it is run**, by `run` or by `test`, which is all its user can do.
- **How long a project's own checking takes.** `--budget` is given to each declaration anew, so a file of many heavy ones takes as long as its author likes.
- **What an editor writes.** The server answers with edits, and an editor that formats as it saves writes where its own file leads.
- **Another user of the same machine.**

## The rule

**A project is followed inside itself, and the user wherever they point.** Stage 1 lands it as the decision of that name, `documentation/design/tooling/a-project-is-followed-inside-itself-and-the-user-wherever-they-point.md`, in these words, and each later stage is held to it and brings the part of it that it makes true.

> **Decision.** Whoever wrote a project chose its files, its links and its manifests, and whoever runs a command chose the command. What the project says is followed inside the project, and what the user says wherever it leads. So a project somebody else wrote is checked, formatted, built, documented, opened in an editor and fetched for with nothing outside it changed by the toolchain. Running its program, by `run` or by `test`, is the user's word that it may do what they can.
>
> - **The user's word** is an argument, a flag's value, a variable of the environment and the configuration of the programs a command runs. The directory `--output` names, the manifest `--manifest` names and the cabinet `CURIOS_CABINET` names are each followed, through a link too, also one the project holds. What stands beneath a directory they named is not what they named. One argument is held to more: a file `format` is to rewrite, whose link may not lead out of the project, since a shell that writes out `*.crs` names files nobody chose.
> - **A write or a removal goes through no link the project holds.** A link on the way to a file is refused, before anything is written. A generated file replaces a link that stands in its own place. A source or a manifest is rewritten where its link leads only inside the governing root.
> - **A read may lead outside, since it changes nothing**, by a link or by a `path` row.
>
> **Rationale.**
>
> - **A user reads a project before they trust it, and these are the commands they read it with.** A tool that acts outside a project on the project's word has made that choice for them.
> - **The line is who chose, and not how dangerous a thing is.** A list of dangerous places is never complete, where every path, address and text has one author.
>
> **Rejected.** A question of trust asked at each project, which comes before the user has read anything and protects nothing after a yes. Every link in a project refused, which stops tools that lay sources out as links. A read refused outside the project, which stops the same tools, and a `path` row, for no gain. A sandbox around each command, which every system builds otherwise, and which the programs that fetch would have to stand outside of.

## What is wrong today

Shown on 2026-12-22 with the compiler built from `d740e849a`, unless a line says it was read.

- **An output is written through a link beneath the directory named.** With `site/static` a link to another folder, `document --output site` puts its stylesheet over the file there. `compile --target browser --output` does the same by reading, and there the project also chooses the file's name and what is in it.
- **A source outside the project is rewritten.** `format`, where `lib.crs` is a link to a file elsewhere, rewrites that file. `pin` does so to a linked `curios.toml`, by reading.
- **A source may have no end.** One that is a link to `/dev/zero` is read until memory runs out: `check` was killed at 1 GB. By reading, the editor's server reads it the same way.
- **A few files make a module tree of any size.** Directories that each hold two links to the next double the modules at every level: 21 files in ten levels took `check` 4.7 s, and 17 in eight levels 0.6 s, where as many files without links took 0.2 s. By count, sixteen levels are 131,070 modules.
- **A page gives away what the project hides.** A `static` entry `"x" = ".git/config"` puts that file in the page, where the project's JavaScript can read it and send it on. It may hold a token. A directory served whole passes such names over.
- **A store is believed wherever it stands.** A project copied with its `.curios/` runs what is stored there and compiles nothing, and what a record is held to can be computed by anybody: with one program's stored executable put in another's place and its digest worked out again, `run` printed what the source does not say, where with the digest left alone it compiled the source. By reading, a verdict no checker reached can be stored the same way.
- **A module's export names steer the terminal.** `pin foreign` prints them as they are, escape sequences included, in the one report that says nothing verified the download.
- **A dependency's row is fetched as if the user had written it.** Its address may be a file or a device of this machine. `curl` reads `[1-3]` in one as three requests. By reading: no line says where a fetch goes, so a password `git` asks for is asked for nobody knows whom; and the user's own row for the same hash does not come first, so a dependency's bad address cannot be mended from the project.

## Decided

- **`--output` is followed, and a link beneath it is refused** where it stands on the way to a file to be written, before anything is written. The directory named is followed also where the project itself holds that name as a link. Other links beneath it are left alone. The alternative, taking the link away, removes something the user or their project made.
- **A file outside the governing root is read and never rewritten.** `format` and `pin` refuse it before the first write. The root is the one above the path as it was written, not above what a link there leads to, and for a file no package governs it is the directory the file stands in. A source shared by packages under no umbrella is formatted where it lies. Refusing to read it as well would stop build tools that lay sources out as links, for no gain.
- **`format` holds a file named outright to the same, and says where its link leads.** A shell writes out `*.crs`, so a name on the command line may be one nobody chose. Whoever means that file names the place shown. A manifest `--manifest` names is still written through its link.
- **What a project names as a source is a file.** A pipe, a socket or a device is refused before it is opened. What the command line names is read as what it is.
- **No two modules of a unit keep their children in one directory**, each directory taken as what it resolves to. The second `mod` is refused. One file may still be two modules, and a directory linked once is followed. A limit on how many modules a unit holds would be a number with no reason.
- **A page serves nothing kept under a name that begins with a dot**, whether an entry names it or a directory holds it. `.well-known` has no exception: `".well-known" = "well-known"` keeps the page's path, and only the folder in the project is renamed. An exception would be a list to keep.
- **A store is believed only in the directory it was made in.** Its objects are kept under a name made of the compiler and of that directory's inode and time of creation. A clone makes the directory anew, so its author cannot know the name. A copied or restored project compiles once more.
- **A store `CURIOS_CABINET` names keeps the compiler's name alone**, since the user vouches for it, unless its path, as written or as resolved, lies inside the governing root. That one is the project's own, whoever named it: it takes the directory's name, and is asked for links. A job that keeps a store between runs names a directory outside the checkout.
- **A delivered package's row is fetched over a network**: `https`, `http`, `ssh` or `git` for a package, `https` or `http` for a module. The row's text is judged, before anything runs, and never what the user's `git` makes of it: a mirror they configured is their word. `GIT_PROTOCOL_FROM_USER` is not used, since it passes a file for whoever set `protocol.file.allow` and refuses that mirror.
- **An address is shown as its fetch begins, without what stands before its `@`** where it is `https` or `http`, and a failed fetch shows it the same way: a build's log is kept, and the reader needs the place. A password asked for then stands under the place it is for.

## What stays

- **The rows of the project's own manifests** are fetched from wherever they say, a file of this machine included. In a cloned project those are a stranger's rows, but no command can tell a cloned manifest from one the user wrote, and refusing them would take rows that name a file from everybody.
- **A delivery's size and time**, for the reasons [the decision on pins](../../../curios-package/README.md#a-pin-is-derived-by-one-command-and-checked-everywhere-else) gives.
- **What `git` and `ssh` ask**, a password, an unknown host's key or a passphrase.
- **What `wonder` answers on standard output** is written as it is, a dependency's documentation included, since programs read it.

## Stages

Stages 2, 3 and 4 wait on stage 1 alone, and stage 5 on stage 4.

1. **What is written stays where it was pointed.** `curios-common`'s `staged.rs` answers the first link on the way from a directory to a file beneath it; `emit_page` and `write_documentation` ask it of every file before the first is written, and `served.rs` drops its own walk for it. `format` holds each file it would rewrite against the governing root before it rewrites one, and not under `--check`; `pin` holds the manifest it found. The decision lands here. Check: a page and a library's pages refused through a link beneath `--output`, with the file outside unchanged and nothing written, and written where the link stands elsewhere in that directory; a linked source outside the root refused, found or named outright, with the place it leads to in the refusal; a linked manifest outside the root refused where it was found; a source linked inside the root, a manifest `--manifest` names and `--check` accepted.
2. **What is read is a file, and what is served is not hidden.** One owner in `curios-common` opens a file to be read whole and refuses what is neither a file nor a directory. Every read of a source, a manifest, a carried module and an entry of the store goes through it, save the one that takes in a text the command line names by a path that is no file. `RootSource` keeps which module's children each directory it read holds, and refuses a second. `static` refuses a path with a segment that begins with a dot, in place of its rule on `.curios/`. Check: a source and a manifest linked to `/dev/null` refused, and an empty file accepted; two modules whose directories are links to one refused at the second `mod`, a directory linked once and two modules that are one file accepted; `.git/config`, `web/.env` and `.curios/native` refused as served, and `".well-known" = "well-known"` accepted.
3. **A store is believed only where it was made.** It opens with two readings. *Does a directory keep its inode and its time of creation* over a remount on btrfs and on ext4, and over the first write to a container's layered file system? On btrfs the time of creation stood after a restart, read on 2026-12-22; the rest is open. Where one does not last, nothing is kept in a store nobody named, and the first `store` line says why. *Does unpacking an archive set the time of creation* on macOS's volumes (`mkdir a; touch -t 202001010000 a; stat -f %B a`)? If it does, the decision and the reference promise this of a clone and not of an archive there, and what is missing is filed as this stage lands. Then `Cabinet::objects_of` takes the name; `Cabinet` records whether it was named; a store found by a delivered tree's path, or inside the governing root, never counts as named; and `Verdicts::collect` spares both names of its compiler, so that two commands that differ in `CURIOS_CABINET` do not empty each other's store. The name is safe because nobody else sees it, so nothing prints it: a write that fails names the store and not the object, which `replace` names today. The refusal of a `.curios` in a delivered tree is weighed again, since a copied store is no longer believed. Check: a copied project compiles, and the second command there does not; one copied and run with `CURIOS_CABINET=.curios/cabinet` compiles; one moved within a file system compiles nothing; a store outside the project, named by `CURIOS_CABINET`, is believed after a copy; neither name's objects go when the other files.
4. **What a command reads is drawn.** A `Piece` of the transcript is taken as it stands from a literal alone, and any other text goes through `drawn`, so the type holds the rule and no site has to remember it; the two strings that reach the terminal and are no `Piece`, in `report/live.rs` and `report/plain.rs`, go through it as well. Check: a module whose export holds an escape sequence and a line's end is reported on one line, with neither obeyed.
5. **A stranger's address is asked of a network, and shown.** `curl` takes `--globoff`; a delivered package's row that names no network is refused before anything runs; the project's own rows are fetched before a delivered package's; and each fetch is told beside its address, drawn as stage 4 draws it. Check: a delivered `file://` row refused, whatever `protocol.file.allow` says, and the user's own accepted; a mirror by `insteadOf` delivers; a row the project pins at another address is taken from there; an address that holds a pattern names one module; and an address that holds a token is shown without it.

## Rejected

- **A question asked of each project, "do you trust it?"**, as editors ask. It comes before the user has read anything, nobody answers it in a build, and after a yes it protects nothing. An editor's own question still stands in front of the server.
- **Refusing every link in a project**, which takes from honest projects what a check on writing already makes harmless.
- **The store in the user's own directory**, which [the decision on `.curios/`](../../../curios-package/README.md#curios-goes-where-a-manifest-governs-and-its-cabinet-nowhere-it-was-not-pointed) rejects; **a store refused where `git` tracks it**, which an archive gets past and which asks `git` at every command; **a sentence telling the user to delete a `.curios/` they did not make**, which leaves the danger with whoever has not read it.
- **Refusing addresses of the local network** in a delivered row, which cuts off a company's own registry, and which a name that resolves there gets past.
- **Asking for no password for a delivered row.** What the user types is their own word, `ssh` and graphical password programs would go on asking, and the address shown says who asks.

## Retirement

Each stage takes its rule to its owner as it lands: its part of the decision, the reference, `curios-package`'s README, and the decisions it makes false, which are the page's on names that begin with a dot (stage 2) and [Cached verdicts](../../design/soundness/cached-verdicts.md) on a cabinet whose bytes no walk wrote (stage 3). With stage 5 landed, the specification is deleted.
