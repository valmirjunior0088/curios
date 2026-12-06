# One meaning has one spelling in `/std`, at one path

**Adopted, and not refined yet.** A reader of `/std` predicts a function's name, its module and what it answers from the one read before it, and finds each declaration at one path, with a subject's page opening on what a program calls. The user adopted it on 2026-12-06: every program written over `/std` learns its names, each day adds programs over the names that move, and no stability is promised yet, so a rename costs one sweep now and a second library once one is. It is taken after [`/std` answers nothing it made up and takes nothing it cannot honour](100-std-answers-nothing-it-made-up-and-takes-nothing-it-cannot-honour.md), which moves the signatures this renames.

**Its next step is refinement**: a spelling for each point of *Open*, put to the user.

## What is wrong today

Read off the consumer's view at `914c72863`, `curios document --std`: 1,925 public items on 186 pages. [`/std` is laid out by purity, subject and kind](../../../curios-prelude-build/README.md#std-is-laid-out-by-purity-subject-and-kind) states that one meaning has one spelling, and each point below departs from it or from a sentence beside it.

- **The conversion rule is followed by seventeen functions and departed from by thirty-six.** The decision states that "conversions are `of_T` and `to_T`, the plain form taking the bound and the `try_` form answering an `Option`". Seventeen follow it: `Flt/try_to_nat`, `try_to_int`, `try_of_le_bytes` and `try_log_b`, `time`'s `Date/try_of`, `Time/try_of`, `Month/try_of_nat`, `Weekday/try_of_nat` and `Offset/try_of_seconds`, `Str/At`'s five, and the `try_get` of `Bytes`, `List` and `Map`. Thirty-six `of_` and `to_` functions answer an `Option` or a `Result` under the plain name: every `of_str` and `of_hex_str`, nineteen of them; `Char/of_nat`, `of_ascii`, `to_ascii` and `of_hex_digit`; `Str/of_bytes` and `Path/to_str`; `Json/Number/of_flt` and `to_int`; `Tui/Mode/of_number` and `Tui/Glyph/of_cluster`; `http/Field/Value/of_bytes`, `to_str` and `of_timestamp`; and `http`'s `Framing/of_request` and `of_reply`, `Request/of_bytes` and `Response/of_bytes`. `Char/of_nat` and `Month/try_of_nat` are one shape under two names.
- **A constructor that takes its proof has four names**: `of` (`Date/of`, `Time/of`, `http/Field/of`), `lit` (`Url/lit`, `Field/Value/lit`), `declare` (`Cli/declare`) and `of_char` (`Tui/Glyph/of_char`).
- **A conversion's module cannot be predicted.** `Nat/to_byte` and `Byte/to_nat`, `Nat/to_int` and `Int/to_nat` each stand in the module of what they read, with no `Byte/of_nat` and no `Int/of_nat`; `Char/of_nat` and `Char/to_nat`, `Nat/of_str` and `Nat/to_str` both stand in one.
- **`contains` asks for a character of a `Str`.** `Str/contains(s, target: Char)`, and the piece of text is `Str/has_substr`, where the decision keeps `has` for a key.
- **`join` takes its subject second**: `Str/join(sep, parts)` and `Bytes/join(sep, parts)`, where the decision has the subject first.
- **A shift of `Bytes` moves bytes and a shift of `Byte`, `Nat` and `Int` moves bits**, under the one name each: `shl`, `shr`, `rotl`, `rotr`.
- **Two differences read their operands in opposite orders**: `Timestamp/diff(a, b)` is how long after `b` the moment `a` is, and `Date/days_between(a, b)` how many days after `a` the date `b` is.
- **`http/get(url)` performs nothing.** It builds the `Request` that `http/perform` sends.
- **`find_index` and `index_of` answer three things**: an `Option(Nat)` of a `List`, the index beside its bound of `Bytes`, and an `At(s)` of a `Str`. The `List`'s is the one that drops what it found.
- **One outcome is spelled two ways.** `Channel/try_push` answers a `Push`, taken, full or closed, and `Channel/push` a `Bool`.
- **A declaration stands at two paths.** Twenty of `/std/Cli/Parsed`'s names are `/std/Cli`'s too (`Parsed`, `Slot`, `Values`, `get`, `read`, `on`, `dispatch` among them), and `http/Request/get` and `post` are `http/get` and `http/post`.
- **A subject's page opens on machinery.** `/std/Str` lists `classify`, `step`, `scan_from`, `count_scalars`, `Class` and `Scan` ahead of everything a program calls: the UTF-8 scan `Str/Valid` is stated through, public because `Str`'s representation mentions it and re-exported at the root (`curios-prelude-build/std/Str.crs`). `Parse/Error` holds `committed`, a combinator's bookkeeping, beside the message and the offset its reader wants. `time/iso8601/whole` and `digits` are a parser's utilities in a module of time.
- **`tcp/resolve` answers what nothing takes.** It answers `Bytes`, "as the socket operations take it", and no public operation takes an address: `connect` and `listen` take a host and a port.
- **`/std` writes for itself what a program writes again.** `Json/decode` and `Toml/strings` each declare `scalar` and `hex_digit()`, and `time/iso8601` declares `digit()`, where `Parse/str` has none of them. Absent beside what stands: `Vec/get`, `to_list` and `fold` beside `Vec/set`, so a vector is read through its `list`; `Try/map` and `Io/map` beside `Option/map`, `Result/map` and `Parse/map`; `Bytes/is_empty`, `starts_with` and `concat` beside `Str`'s; `List/first` and `append` beside `List/last` and `Vec/append`; `Str/of_list` beside `Str/to_list`; `Result/get` beside `Option/get`; `Duration/to_micros` beside `of_micros`; a `Str`'s length in bytes, which its readers spell `Bytes/length(s.bytes)`; and a parser's position, which no primitive of `Parse` answers.
- **Forty-eight public names say nothing.** Most are lemmas; `Map/empty`, `Set/empty`, `Path/to_bytes`, `time/Instant/now`, `Tui/Glyph/space`, the types `Json` and `Toml`, and four of `Cli/Parsed`'s slot functions are among them.

## Weighed and left

Each case read on its own, and left as it stands (agreed by the user on 2026-12-06).

- **Public, and rightly.** `Cli`'s slot machinery, since the type of `get` computes through it; what a derived witness is written in, `Hash/Key/then` and `last`, `Ord/by_tag`, `Spell/call`, `hidden` and `record`, `Ordering/chains` and `Hash/delimited`; `http/read`, `Io/Reader/piece`, `Io/Reader/take` and `Io/Latch`, which two decisions keep as pieces that hold no stream; the loop's pure pieces, `Tui/render`, `Tui/Input/decode`, `Tui/Frame` and `Constraint/distribute`; and `Char`'s Unicode properties, which `Str` and `Tui/Glyph` read.
- **Opaque, and rightly.** A handle or a cell (`File`, `Tty`, `Serial`, `tcp/Socket`, `tcp/Listener`, `Proc/Child`, `Channel`, `Box`, `Io/Scope`, `Io/Future`, `Io/Reader`, `Tui/Session`), whose identity the host grants and no proposition states; `time/Instant`, which only this run's clock makes; `time/Duration` and `Timestamp`, where opacity buys a unit named at every construction; `Map`, whose invariant is stated and hidden with its trie; `Set`, `Path`, `State`, `Try` and `Flt/Env`, which hide nothing a program misses, both directions being public; `Parse/Of` and `Parse/At`, whose invariant the type already states; and `Tui/Glyph`, whose cached width could be stated and gains nothing opened.
- **Private, and rightly.** Each codec's `ws()` and number grammar, which differ by format, as the decision's rejection of one grammar read by another states.

## Peers

- **Rust** reviews every API against a written checklist: a conversion's prefix by its cost and ownership, arguments validated, a newtype for a distinction, a sealed trait ([API Guidelines](https://rust-lang.github.io/api-guidelines/checklist.html)).
- **Lean 4** gives four suffixes one meaning each: `get` takes the proof, `get?` answers an `Option`, `get!` panics and `getD` takes a default ([its reference](https://lean-lang.org/doc/reference/4.36.0/Basic-Types/Optional-Values/)).
- **Jane Street's Base** pairs `find` with `find_exn` throughout ([Uniformity of interface](https://blog.janestreet.com/core-principles-uniformity-of-interface/)), and OCaml's `Stdlib`, which left its conventions open, is the library it replaces ([a 2025 thread](https://discuss.ocaml.org/t/stdlib-vs-base-in-2025-beginner/16626)).
- **Swift** states one goal, clarity at the point of use ([API Design Guidelines](https://www.swift.org/documentation/api-design-guidelines)).
- **Go** repairs an API as a second package, `math/rand/v2`, since "mistakes in the original APIs … cannot be fixed compatibly" ([its blog](https://go.dev/blog/randv2)).
- **Elm 0.19** closed the code its packages reached into, and broke the programs that needed it ([its forum](https://discourse.elm-lang.org/t/native-code-in-0-19/826)): what a program reaches for is given a public form before the internal one is closed.

## Settled

- **The conversion rule is restated, and only what departs from the restated rule moves** (decided by the user on 2026-12-06): text is read by `of_str`, answering an `Option`, and `try_` names the twin of a function that takes a proof.

## Open

- **The restated rule's sentence for a checked conversion with no twin**, `Char/of_nat` against `Month/try_of_nat`, and the list of names it moves.
- **The one name of a constructor that takes its proof**, among `of`, `lit` and `declare`.
- **Where a conversion stands**: with what it reads, or with the richer of its two types.
- **`contains` and `has_substr`**, `join`'s order, the `Bytes` shifts' names, the two differences' order, `http/get`, `List/find_index`'s answer and `Channel/push`'s: each a spelling to choose.
- **Which of `Cli`'s two paths stays**, and `http`'s.
- **Whether `tcp/resolve` is private or answers an address an operation takes.**
- **Which of the absent functions join**, each by a caller in the tree or a program's.
- **What holds the rule**: a test over the library's record, as `the_std_record_names_every_authored_source_and_no_other` holds the layout's, or its reviewers.

## Stages

Set at refinement, each put to the user before it is taken.

## Verification and retirement

- Each name `/std` exposes follows the restated rule, and each declaration stands at one path.
- Every program of `programs/`, the compiler's tests and the documents is written over the names that stand.
- Every public name carries its documentation.
- Then this is deleted, its number left as a gap, with [`/std` is laid out by purity, subject and kind](../../../curios-prelude-build/README.md#std-is-laid-out-by-purity-subject-and-kind) restated with the rule as it was settled.
