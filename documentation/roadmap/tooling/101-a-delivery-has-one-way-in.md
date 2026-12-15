# A delivery has one way in

**Adopted.** What a manifest names from outside its package, a tree or a module, is fetched, held to its rules, hashed and filed by one owner, which `curios curate` and `curios pin` both ask. Today each has its own way through, so a rule one keeps the other does not: two fetches of one tree fail each other, a refusal names a command that cannot mend it, and a package whose pin has not moved may compile to another program. Refined on 2026-12-15, each defect shown again with the compiler built from `6bb9f19c3`; a tree in the cabinet is hashed again wherever the graph locates it.

**Its next step is a delivery, stage 2.**

## What is wrong today

**A delivery is made twice over.** `curate` (`curate.rs`) and `pin` each stage, fetch, hash and file, in code of their own.

- `curate` stages at the digest's name with `fetching` after it, one path for every process, and begins by removing it; `pin` stages by its process's id. Two packages that name one tree, fetched at once, failed in twelve tries of twelve.
- A mismatched hash is answered with `curios pin dependency dep --refresh` whichever manifest the row stands in: an umbrella's catalog has no row that command can write, and a row of a delivered package's own manifest is its publisher's, which that command, run in the consumer, does not reach.
- The words of a `git` that cannot be run name `curate` as the only command that fetches, under `pin` too.
- `pin` writes its manifest and then describes what it fetched, where the decision [A pin is derived by one command, and checked everywhere else](../../../curios-package/README.md#a-pin-is-derived-by-one-command-and-checked-everywhere-else) says that a fetch is described before its pin is written: a pin whose write is refused never describes it. And whether it would write is answered twice: `curios pin --check` says `unchanged`, exit 0, over a row whose leftover `url` the pin then removes, saying `unchanged` again.

**A delivered package may depend on what its hash does not cover.** A row is answered by its kind alone (`Walk::point`, `curios-package/src/graph.rs`, and the walk of `curate.rs`), and neither asks whether the package that wrote it was delivered by a pin.

- A package pinned by `git` whose manifest names a `path` outside its tree is accepted by `pin`, `curate` and `run`. With that directory's file edited, and the consumer's manifest and pin untouched, `curios run` prints the new text. An author who leaves `../base` in what they publish gives each consumer a refusal, or whatever stands there.
- Its `member = true` is answered by the umbrella of the consumer, so it compiles against the consumer's own package of that name, where the compiler's own words are that "a marker is answered by the umbrella whose `members` list the package that wrote it". `catalog = true` takes the same way, read in the code and not run.

**What the cabinet holds is read by two rules.** A module is hashed wherever it is used, and one that is missing is refused `unreadable file` with the cabinet's own path, read in the code; a tree is taken as it stands, and one that is missing is refused `not fetched`, with the command that fetches it. A tree edited inside the cabinet is compiled as if it had been accepted, and `curate`, which asks only whether its directory is there, never fetches it again.

## How peers answer it

- **Cargo** looks for a fetched package's `path` row in the repository it was fetched from, and on the disk only for a package that is itself on the disk ([`util/toml/mod.rs`](https://github.com/rust-lang/cargo/blob/rust-1.90.0/src/cargo/util/toml/mod.rs#L2389)). **Go** ignores a dependency's `replace`, the one line that may name a local path: "`replace` directives only apply in the main module's `go.mod` file and are ignored in other modules" ([Go Modules Reference](https://go.dev/ref/mod#go-mod-file-replace)).
- **To adopt:** Cargo's rule for a `path`. **To avoid:** Go's ignored `replace`: a row passed over leaves the package's own name for it unanswered, where a refusal says why.

## The design

- **One owner delivers.** It stages in a directory it claims and never one it clears, asks the transport, refuses what cannot be hashed, hashes, describes and files, and answers the digest and what it found. `curate` holds that digest to the row's; `pin` writes it into the row. Both are told of the same events in the same order: asked, arrived, described, filed.
- **A refusal of a delivery is the row's.** The row says which table it stands in and whose manifest holds it, so it says which command mends it, or that none does: an umbrella's catalog row is written by hand, and a delivered package's rows by its publisher.
- **A pin computes its change once**: the keys it sets, those it clears and whether the row is new. `--check`, the write and the report read that.
- **A delivered package depends on what its hash covers**: a `git` row, whose own hash the tree states, or a `path` that stays inside the delivered tree, so a package and the one vendored beside it work as they do today. Any other row of it is refused at the consumer's row that pinned the package, naming the package and the row in it, since the consumer cannot edit that manifest. `pin` asks it of what it fetched, before it writes, and the walks of the graph ask it again.
- **The cabinet answers for what it holds in one place**, a tree or a module: what is missing is `not fetched`, with the row's source, its hash and `curios curate`, and what no longer hashes to its name is refused as altered, and fetched again by the next `curate`. A tree is hashed wherever the graph locates it, as a module is wherever it is read.

## Stage 2: one owner delivers

`curate` and `pin` ask it, and what each of them did for itself goes.

**Check.** Two fetches of one tree at once are both accepted. A catalog row's mismatched hash names no command, and a `git` that cannot be run names no command as the only one that fetches. A pin whose write is refused has described what it fetched. Over a row with a leftover `url`, `--check` exits 1 and the pin says the key it removed.

## Stage 3: a delivered package depends on what its hash covers

**Check.** A pinned package with a `path` row out of its tree, absolute or climbing, with `member = true` and with `catalog = true`, is refused by `pin` with the manifest unwritten, and by `curate` and `check` where the pin was already written. A `path` to a sibling inside the delivered tree is accepted. A mismatched hash on a row of a delivered package's own manifest names no command. `/std` and every package of the tests resolve as before.

## Stage 4: the cabinet answers for what it holds

**Check.** A package with a `git` row, and one with a fetched module, are refused `not fetched` over an empty cabinet, naming `curios curate`, before the program is built. A tree or a module edited inside the cabinet is refused before anything is compiled from it, and the `curate` after it fetches it again.

## Retirement

Each stage restates what it moves in `curios-package/README.md` and `documentation/usage.md` as it lands: the decision on the pin comes to state the one owner. Once stage 4 lands, the specification is deleted.
