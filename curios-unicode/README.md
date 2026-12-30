# curios-unicode

The Unicode Character Database the toolchain pins, read once. The build script reads the files of one version of the database, which a step keeps beside this crate at the digest the task files pin, and writes the runs of scalars each property gives a class; the crate answers a scalar's properties from them, segments text into extended grapheme clusters and puts it in its canonical decomposition by them, and hands the same tables on packed for `/sys`. What the compiler reads of a character and what a Curios program reads of it are therefore one table.

## Design

### The database is pinned by the task files, fetched by a step and read by the build

**Decision.** The database is data of the task files, `[data.unicode]` of `xtask/tasks.toml`: one version, the files the tables are built from — `EastAsianWidth.txt`, `emoji/emoji-data.txt`, `auxiliary/GraphemeBreakProperty.txt`, `DerivedCoreProperties.txt`, `UnicodeData.txt`, `PropList.txt`, `SpecialCasing.txt`, `CaseFolding.txt` and `DerivedNormalizationProps.txt` — with the conformance files the tables are held to, `auxiliary/GraphemeBreakTest.txt` and `NormalizationTest.txt`, and one SHA-256 over them all. `cargo xtask` fetches them from `unicode.org` before the first step of any run and keeps them beside this crate, in `.artifacts/unicode-<version>/` ([`xtask`'s README](../xtask/README.md#data-a-step-or-a-build-reads-is-fetched-at-its-version-checked-by-the-digest-of-its-files-and-kept-beside-what-reads-it)). `build.rs` names the version it reads, finds the files there through its own manifest's directory and writes the tables; it fetches nothing, and a build that finds no database says what keeps one. The conformance files are test support's, `src/test_support.rs`, read where the build script says the database is kept, for this crate's tests and, under `test-support`, another's. A new version is a change of the version in both places and of the digest, and nothing generated is committed.

**Rationale.** The database is an external source of data, so it enters at one place ([A dependency is stated once and taken where it is needed](../documentation/design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md)): this crate alone reads the files and says what its tables are of. A digest makes the build's input exact without carrying the database in the tree, and the tables are derived, so a committed copy of them would be a second statement of the files it was read from. The fetch is a step's and not the build's because this crate stands under every crate of the compiler: a build script that fetches links a network client and its TLS stack there, so whatever builds that stack again builds the compiler again with it, and a build needs the network where a step has it once. A conformance file is read by tests alone, so no build reads it and no table holds its cases.

**Rejected.** The files fetched by the build script, as they were: the client under every crate, as above. The conformance files written into the tables behind a gate: cases rustc reads in every build, for tests alone. The conformance cases held by a step rather than this crate's tests: a second reader of the database's files. The files vendored in the tree with a generated module committed beside them and a test refusing drift, as the crates a registry distributes do for readers who build with no step to run: the same exactness, at the price of the files in the tree and an artifact to regenerate by hand, where every build of this crate has a step before it. A crate of another's tables, such as `unicode-width` or `unicode-segmentation`: their version is theirs, and `/sys` would carry a table read from a database the compiler does not name. Rust's own `char` methods for what the language reads of a character, its letters, digits, white space and controls: their version is the Rust toolchain's, which trails the pinned one, so an identifier spelled with a letter the pinned database adds would be refused.

### The library's enums are the classes

**Decision.** Each class set is one enum, declared once with the name `/sys` gives each class's code, and the build script writes every run of the tables as the variant it is, named from the database's own spelling. A class's code is its place in its enum. The class of a scalar no run names is the one the file's `@missing` line gives the whole range, and its runs are left out of the table.

**Rationale.** A class the database names and the enum lacks is refused where the crate compiles, so the build script holds no list of classes and nothing states one twice.

### The three properties a cluster reads are packed as one table

**Decision.** `/sys` carries `Grapheme_Cluster_Break`, `Indic_Conjunct_Break` and `Extended_Pictographic` as one table of runs, each run's code holding a scalar's three classes in one byte: the first in ones, the second in sixteens and the third in sixty-fours. The table is made from the three properties' runs where it is packed, and this crate's own lookups read those runs still. `/std/Char/ClusterBreak` reads the three at once, and a question about one of them is a field of its answer.

**Rationale.** The rules of UAX #29 read all three of every character, and a search is most of what a question costs, so three tables are three searches where one answers. The three change class at many of the same scalars, so the one table is smaller than the three beside each other.

**Rejected.** The three tables kept beside the one, for a program that asks one alone: the database twice in the library, to save a search a step or two. A code numbering the combinations that occur: smaller by nothing, a run's code being a byte already, and a second table to say what each number means.

### A property's table opens with a page of its first 259 scalars

**Decision.** `/sys` carries each property's table as a page, the code of every scalar below U+0103 in a byte each, and behind it the runs of the scalars from U+0103 on, one that goes past the page written from where the page ends. The page is the room of 37 runs, so a run stands at seven times its place, the page counted in runs. `class`, in `/std/Char/unicode`, reads the byte of a scalar the page holds and searches the runs for any other. This crate's own lookups search the runs they are read from.

**Rationale.** A text in English or another Western European language is nearly all below U+0100, and a search takes its steps however common the scalar it is asked of. The page is cut from the property's runs where the table is packed, so a scalar's class is stated once and `/std` holds no rule of its own beside the database's, and a program carries the pages of the properties it asks alone. A page adds some 200 bytes to a table. Go's `unicode` answers below U+0100 by such a page and searches past it.

**Rejected.** A `match` for ASCII in `/std`, as Rust's `char` has: it states what the table states, and owes a proof that the two agree. Pages for every scalar, one table for every property: no search, at the price of a program that asks one small property carrying the whole, and of `/std` showing by reduction that every entry stays inside its table. A page of 256 scalars, the round number: a run then stands 256 bytes further than its place says, and each key a search reads is an addition more. The page behind the runs: the same for every scalar the page holds, the common ones. A page of 128 scalars: some 100 bytes a table fewer, and a search for every accented letter of Western Europe.

### A mapping is packed as records whose first target moves with the scalar

**Decision.** A case mapping is read off the database's rows — upper and lower case the simple mapping of `UnicodeData.txt` with the unconditional rows of `SpecialCasing.txt` over it, folding the common and full rows of `CaseFolding.txt` — and written as records, each covering the scalars from its first to its last a step of one or two apart, each scalar becoming one to three: the record's first target moved as far as the scalar is from the record's first, then the others as written. `/sys` carries a record in seventeen bytes, a target the record does not have written as U+0000, so that every target slot holds a scalar value.

**Rationale.** A mapping changes some 1,500 scalars, most a constant distance from what they become, many in runs where upper and lower case alternate; a record that steps by two holds such a run as Go's `CaseRanges` marks one `UpperLower`, so a mapping takes some 190 to 270 records. One shape for a scalar that becomes one and one that becomes several keeps one search and one fact over a table, which `/std/Char` holds by reduction when `/std` is built, so each character a lookup builds carries the proof that it is a scalar value; with every slot a scalar value, the fact states a record's targets with no case for how many it has.

**Rejected.** Records of one target beside a table of the scalars that become several: about a third smaller, at two searches a lookup and two facts a mapping. A pair for each scalar, as Rust's own tables are: some six times the records. A class code a run indexing a list of distances, as the property tables carry codes: a second table to read and to hold a fact of, and an alternating run spelled scalar by scalar.

### A mapping has a page of what its first 259 scalars become

**Decision.** `/sys` carries beside each mapping's records a page: what every scalar below U+0103 becomes, three bytes each, itself where the mapping leaves it. One that becomes several has U+0000 there and is read from its record. A record whose every scalar the page answers for is left out of the records. `mapping`, in `/std/Char/unicode`, reads the page and searches the records for any other scalar.

**Rationale.** The scalars are those a property's page holds, for its reason. Written as what each becomes, the page is a table of scalars as a decomposition's is, read and proved by what reads and proves that one, and a letter costs one read. Of these scalars `ß` alone becomes several. It adds 777 bytes to a mapping, which only a program that asks the mapping carries.

**Rejected.** A page that says which record covers a scalar, a third of the size: every letter then reads its record's seventeen bytes and computes its target. The page ahead of the records in one table, as a property's is: each fact about a record then excepts the places the page takes, and the search has to state that its answer lies past them.

### A decomposition is packed whole, as entries naming a run of a table of scalars

**Decision.** The canonical and the compatibility decompositions are read off field 5 of `UnicodeData.txt` and written fully decomposed, each scalar as every scalar it ends at once nothing it becomes decomposes again; the compatibility decomposition holds only the scalars whose decomposition under every mapping differs from the canonical one. `/sys` carries each as two tables: entries of seven bytes, a scalar and the place its scalars start in the second table and how many there are, and the scalars, three bytes each. The canonical combining classes are a property's table, its code the class, and the primary composites, each pair a canonical decomposition of two scalars names but one `DerivedNormalizationProps.txt` marks `Full_Composition_Exclusion`, are records of nine bytes in the order of their pairs. The Hangul syllables decompose and compose by arithmetic, which `/std/Str`'s normalization does, and this crate's canonical decomposition.

**Rationale.** A compatibility decomposition runs to eighteen scalars, past the three a mapping's record holds, and a decomposed scalar rarely sits a constant distance from its neighbours', so a record's run buys nothing here; written whole, a lookup is one search and no recursion, and `/std` holds by reduction when it is built that every scalar of the second table is a scalar value and every entry names places the table holds, so each character a lookup builds carries its proof.

**Rejected.** The mapping's record grown to eighteen targets: a record of sixty-two bytes for the two most decompositions make. Decompositions one level deep, decomposed again as they are read: a search per level, and a recursion `/std` would have to bound. The composites as a mapping over pairs: no record's run holds a pair.

### The pieces are neutral

**Decision.** The crate answers what the database, UAX #29 and UAX #15 say: each property of a scalar, the boundaries of extended grapheme clusters, and the canonical decomposition of a text. How many columns a cluster takes on a terminal is a choice over those properties, and each consumer makes its own: `curios-common`'s caret, and `/std/Tui`.

**Rationale.** Terminals disagree on widths, so a width is a policy, and a shared crate offering one would make every consumer's choice its own.
