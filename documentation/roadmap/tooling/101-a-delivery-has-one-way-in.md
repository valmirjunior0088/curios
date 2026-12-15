# A delivery has one way in

**Adopted.** What a manifest names from outside its package, a tree or a module, is fetched, held to its rules, hashed and filed by one owner, which `curios curate` and `curios pin` both ask. What a delivered package's manifest names is not held to what its hash covers, and what the cabinet holds is read by two rules, so a package whose pin has not moved may compile to another program, and a refusal of a delivered package's row names a command that cannot mend it. Refined on 2026-12-15, each defect shown again with the compiler built from `6bb9f19c3`; a tree in the cabinet is hashed again wherever the graph locates it.

**Its next step is a delivery, stage 3.**

## What is wrong today

**A delivered package may depend on what its hash does not cover.** A row is answered by its kind alone (`Walk::point`, `curios-package/src/graph.rs`, and the walk of `curate.rs`), and neither asks whether the package that wrote it was delivered by a pin.

- A package pinned by `git` whose manifest names a `path` outside its tree is accepted by `pin`, `curate` and `run`. With that directory's file edited, and the consumer's manifest and pin untouched, `curios run` prints the new text. An author who leaves `../base` in what they publish gives each consumer a refusal, or whatever stands there.
- Its `member = true` is answered by the umbrella of the consumer, so it compiles against the consumer's own package of that name, where the compiler's own words are that "a marker is answered by the umbrella whose `members` list the package that wrote it". `catalog = true` takes the same way, read in the code and not run.
- A mismatched hash on a row of its own manifest is answered with `curios pin dependency <name> --refresh`: that row is its publisher's, which the command, run in the consumer, does not reach.

**What the cabinet holds is read by two rules.** A module is hashed wherever it is used, and one that is missing is refused `unreadable file` with the cabinet's own path, read in the code; a tree is taken as it stands, and one that is missing is refused `not fetched`, with the command that fetches it. A tree edited inside the cabinet is compiled as if it had been accepted, and `curate`, which asks only whether its directory is there, never fetches it again.

## How peers answer it

- **Cargo** looks for a fetched package's `path` row in the repository it was fetched from, and on the disk only for a package that is itself on the disk ([`util/toml/mod.rs`](https://github.com/rust-lang/cargo/blob/rust-1.90.0/src/cargo/util/toml/mod.rs#L2389)). **Go** ignores a dependency's `replace`, the one line that may name a local path: "`replace` directives only apply in the main module's `go.mod` file and are ignored in other modules" ([Go Modules Reference](https://go.dev/ref/mod#go-mod-file-replace)).
- **To adopt:** Cargo's rule for a `path`. **To avoid:** Go's ignored `replace`: a row passed over leaves the package's own name for it unanswered, where a refusal says why.

## The design

- **A refusal of a delivered package's row is its publisher's**: it names no command, since none the consumer runs writes that manifest.
- **A delivered package depends on what its hash covers**: a `git` row, whose own hash the tree states, or a `path` that stays inside the delivered tree, so a package and the one vendored beside it work as they do today. Any other row of it is refused at the consumer's row that pinned the package, naming the package and the row in it, since the consumer cannot edit that manifest. `pin` asks it of what it fetched, before it writes, and the walks of the graph ask it again.
- **The cabinet answers for what it holds in one place**, a tree or a module: what is missing is `not fetched`, with the row's source, its hash and `curios curate`, and what no longer hashes to its name is refused as altered, and fetched again by the next `curate`. A tree is hashed wherever the graph locates it, as a module is wherever it is read.

## Stage 3: a delivered package depends on what its hash covers

**Check.** A pinned package with a `path` row out of its tree, absolute or climbing, with `member = true` and with `catalog = true`, is refused by `pin` with the manifest unwritten, and by `curate` and `check` where the pin was already written. A `path` to a sibling inside the delivered tree is accepted. A mismatched hash on a row of a delivered package's own manifest names no command. `/std` and every package of the tests resolve as before.

## Stage 4: the cabinet answers for what it holds

**Check.** A package with a `git` row, and one with a fetched module, are refused `not fetched` over an empty cabinet, naming `curios curate`, before the program is built. A tree or a module edited inside the cabinet is refused before anything is compiled from it, and the `curate` after it fetches it again.

## Retirement

Each stage restates what it moves in `curios-package/README.md` and `documentation/usage.md` as it lands. Once stage 4 lands, the specification is deleted.
