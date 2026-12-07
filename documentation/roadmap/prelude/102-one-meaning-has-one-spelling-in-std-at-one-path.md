# One meaning has one spelling in `/std`, at one path

**Adopted, and refined.** A reader of `/std` predicts a function's name, its module and what it answers from the one read before it, finds each declaration at one path, and meets on a subject's page what a program calls. The user adopted it on 2026-12-06: every program written over `/std` learns its names, each day adds programs over the names that move, and no stability is promised yet, so a rename costs one sweep now and a second library once one is.

**Its next step is a delivery, stage 1.** Its refinement settled every point with the user on 2026-12-06 and 2026-12-07.

## The rule

Settled by the user on 2026-12-07, and stated by [`/std` is laid out by purity, subject and kind](../../../curios-prelude-build/README.md#std-is-laid-out-by-purity-subject-and-kind) once this retires.

- **A conversion is `of_T` or `to_T`, and its plain form cannot fail.** `X/of_T(t)` builds an `X` from a `T` and `X/to_T(x)` reads a `T` out of one, each total or taking the proof of its bound; `try_of_T` and `try_to_T` decide the bound, answering an `Option`, or a `Result` where the refusal says more. Text is read as any value is: `of_str` takes its proof, which a literal discharges where it is written, and `try_of_str` decides it. This replaces the sentence of 2026-12-06 that kept a text read's `of_str` an `Option`, whose one product was a second name, `lit`, for the form that takes the proof.
- **A constructor is `of` or `of_T`.** `of(parts…, @ok)` builds from several parts and `of_T(x, @ok)` from one value; a structure whose representation is open is written as its literal, its proof discharged there (`Html/Name { text = "p" }`), and has no function besides.
- **A conversion stands with the narrower of its two types**, both directions in one module: `Byte/of_nat` beside `Byte/to_nat`. A type states its own text, bytes and list.
- **A type's functions are read through its module, and a declaration stands at one path.** A parent re-exports a type of a public child, never the functions of its module.
- **A subject's page opens on what a program calls.** Machinery is private, or, where a public interface mentions it, public in a module of its own that its subject does not re-export.
- **What `/std` reads twice it writes once, and a function joins where a caller writes it out.**
- **Every public name carries its documentation**: each declaration, constructor, field and member of a concept.
- **Three tests over the library's record hold it**, in `curios-prelude` beside `the_std_record_names_every_authored_source_and_no_other`: a public declaration stands at one path, every public name is documented, and a conversion's answer is read off its name. Argument order, the word a search takes and the module a conversion stands in are its reviewers'.

## What is wrong today

Read off `curios document --std` at `2d232f577`, 189 pages, and the sources it documents.

- **A conversion's name does not say what it answers.** Thirty-eight `of_` and `to_` functions answer an `Option` or a `Result` under the plain name. Twenty read text: the `of_str` of `Bool`, `Int`, `Nat`, `Uuid`, `Html/Name`, `http/Method`, `http/Field/Name`, `http/Field/Value` and `http/Url`, a `Result`, and of `time`'s `Date`, `DateTime`, `Duration`, `Offset`, `OffsetDateTime`, `Time` and `Timestamp`, with `Flt/of_str` and `of_hex_str` and `Flt/rounded`'s two. Eighteen do not: `Char/of_nat`, `of_ascii`, `to_ascii` and `of_hex_digit`, `Str/of_bytes`, `Path/to_str`, `Json/Number/of_flt` and `to_int`, `Flt/to_decimal`, `Tui/Mode/of_number`, `Tui/Glyph/of_cluster`, `http/Field/Value/of_bytes`, `to_str` and `of_timestamp`, `http/Framing/of_request` and `of_reply`, `http/Request/of_bytes` and `http/Response/of_bytes`. Four private functions have the same shape: `Uuid`'s `of_digits`, `http/Field/Value`'s `of_utc`, and `Flt/grammar`'s `of_str_in` and `of_hex_str_in`. Eighteen others spell `try_`, among them `time/Month/try_of_nat`, the shape `Char/of_nat` has under the plain name. `Char/of_hex_digit` reads a character into a number, where `Char/hex_digit` builds the character from one.
- **A constructor that takes its proof is spelled four ways**: `of` (`time/Date/of`, `time/Time/of`, `http/Field/of`, `http/Status/of`), `of_T` (`Tui/Glyph/of_char`, `tcp/Port/of_nat`), `lit` (`http/Url/lit`, `http/Field/Value/lit`), the proof-taking twin of a text read that answers an `Option`, and `declare` (`Cli/declare`), which builds a `Cli` from its parts as `Date/of` builds a date.
- **A conversion's module cannot be predicted.** `/sys` places `Nat/to_byte`, `Nat/to_int`, `Nat/to_flt` and `Int/to_flt` with what they read, "beside the carriers they convert from" (`curios-prelude-build/src/sys_module.rs`), where `Byte/to_nat`, `Int/to_nat`, `Flt/to_nat`, `Flt/rounded/of_nat` and every `of_str` stand with the narrower type, and there is no `Byte/of_nat`, `Int/of_nat` or `Flt/of_nat`. `curios-surface/src/spelling.rs` and `curios-anf/src/print.rs` spell the four where `/sys` places them.
- **A search in text takes a character, and a piece of text is another word.** `Str/contains(s, target: Char)` and `Str/index_of(s, target: Char)` take a character; a piece of text is `Str/has_substr` and `Str/index_of_substr`, `has` being the decision's word for a key.
- **`join` takes its parts second**: `Str/join(sep, parts)` and `Bytes/join(sep, parts)`, where `split(s, sep)`, which they invert, takes its text first.
- **A shift of `Bytes` moves bytes beside a `not` and an `and` that move bits.** `Bytes/shl`, `shr`, `rotl` and `rotr` take the names `Byte`, `Nat` and `Int` shift bits under, toward a high end a run of bytes does not have, and no program calls them.
- **Two differences read their operands in opposite orders**: `time/Timestamp/diff(a, b)` and `time/Instant/diff(a, b)` are how long after `b` the moment `a` is, and `time/Date/days_between(a, b)` how many days after `a` the date `b` is.
- **`List/find_index` and `List/index_of` drop the bound they found**, answering an `Option(Nat)` where `Bytes/find_index` and `Bytes/index_of` answer the index beside `Holds(at < length(b))`.
- **A declaration stands at two paths.** Twenty-six of `/std/Cli/Parsed`'s names are `/std/Cli`'s too, `get`, `read`, `on`, `dispatch`, `Slot` and `Values` among them, and `http/get` and `http/post` are `http/Request/get` and `post`, which perform nothing: `http/perform` sends what they build.
- **A subject's page opens on machinery.** `/std/Str` lists `classify`, `step`, `scan_from`, `count_scalars`, `Class` and `Scan` first: the UTF-8 scan `Str/Valid` is stated through, public since `Str`'s representation mentions it, and re-exported at the root (`curios-prelude-build/std/Str.crs`). `Parse/Error` holds `committed`, a combinator's bookkeeping, beside the message and the offset `Parse/run` answers. `time/iso8601/whole` and `digits` are utilities of `time`'s own parsers, and `tcp/resolve` answers an address, "as the socket operations take it", that no public operation takes.
- **`/std` writes out what it and its programs read again.** `Json/decode` and `Toml/strings` each declare a `hex_digit()` parser, and `time/iso8601` a `digit()` and a `digits(count)`, where `Parse/str` has none of them. The tree writes `List/try_get(l, 0)` 62 times beside `List/last`, `List/get(v.list, i)` 39 times beside `Vec/set`, `Bytes/length(b) == 0` 10 times beside `Str/is_empty`, and a flatten of `Str/of_char` 5 times where `Str/of_list`, the rule's partner of `Str/to_list`, is absent.
- **202 public names say nothing**: 48 declarations, most of them lemmas, with `Map/empty`, `Set/empty`, `Path/to_bytes`, `time/Instant/now`, `Tui/Glyph/space`, the types `Json` and `Toml` and four of `Cli/Parsed`'s slot functions among them; 66 constructors, among them those of `time/Month`, `time/Weekday`, `Flt/Class`, `Tui/Key/Code` and `http/Method`; five members of concepts, `Io/Read`'s `read`, `Io/Finish`'s `finish`, `Io/Close`'s `close`, `ops/Ord`'s `ord` and `Show`'s `show`; and 83 fields of open structures, `time/Date`'s `year`, `Tui/Key`'s `ctrl` and `Proc`'s `stdin` among them.

## Settled

Each decided by the user on 2026-12-07.

- **The thirty-eight take `try_`**, and so do the four private functions of their shape; `http/Url/lit` and `http/Field/Value/lit` become their types' `of_str`; `Char/hex_digit` becomes `Char/of_hex_digit` and `Char/of_hex_digit` `Char/try_to_hex_digit`; `Cli/declare` becomes `Cli/of`.
- **`/sys` places its four conversions with the narrower type**: `Byte/of_nat`, `Int/of_nat`, `Flt/of_nat` and `Flt/of_int`, the default rounding's beside `Flt/rounded`'s.
- **`Str/contains(s, piece: Str)` and `Str/index_of(s, piece: Str)`**, a character searched as `Str/of_char(c)`; `has_substr` and `index_of_substr` leave, and `find` keeps its predicate over characters.
- **`Str/join(parts, sep)` and `Bytes/join(parts, sep)`.**
- **The four `Bytes` shifts leave**, and `curios/src/tests/numeric/packed_word.rs` writes its rotation from `drop` and `slice`.
- **`time/Date/days_between(a, b)` becomes `time/Date/diff(a, b)`**, how many days after `b` the date `a` is.
- **`List/find_index` and `List/index_of` answer the index beside its bound.**
- **`/std/Cli` re-exports `Parsed` alone**, its functions read through it, `Parsed/get(p, "verbose")`; **`/std/http` re-exports `Request` alone**, and `http/get` and `http/post` leave.
- **`Str`'s scan stands at a public `/std/Str/utf8`** that `Str` does not re-export; `committed` and `Parse/Error/commit` leave `Error`, the combinators carrying commitment beside the refusal; `time/iso8601/whole` is private to `/std/time`; `tcp/resolve` is private to `/std/tcp`.
- **`Parse/str/digit()`, `digits(count)` and `hex_digit()` join**, and the codecs' copies go; each codec's `scalar` stays its own, its message being the codec's.
- **`List/first`, `Vec/get`, `Bytes/is_empty` and `Str/of_list` join**, their callers reading them.
- **The 202 names are documented**, constructors, fields and members of concepts included.

## Weighed and left

Each case read on its own and left as it stands, agreed by the user on 2026-12-06 and, for the last three, 2026-12-07.

- **Public, and rightly.** `Cli`'s slot machinery, since the type of `get` computes through it; what a derived witness is written in, `Hash/Key/then` and `last`, `Ord/by_tag`, `Spell/call`, `hidden` and `record`, `Ordering/chains` and `Hash/delimited`; `http/read`, `Io/Reader/piece`, `Io/Reader/take` and `Io/Latch`, which two decisions keep as pieces that hold no stream; the loop's pure pieces, `Tui/render`, `Tui/Input/decode`, `Tui/Frame` and `Constraint/distribute`; and `Char`'s Unicode properties, which `Str` and `Tui/Glyph` read.
- **Opaque, and rightly.** A handle or a cell (`File`, `Tty`, `Serial`, `tcp/Socket`, `tcp/Listener`, `Proc/Child`, `Channel`, `Box`, `Io/Scope`, `Io/Future`, `Io/Reader`, `Tui/Session`), whose identity the host grants and no proposition states; `time/Instant`, which only this run's clock makes; `time/Duration` and `Timestamp`, where opacity buys a unit named at every construction; `Map`, whose invariant is stated and hidden with its trie; `Set`, `Path`, `State`, `Try` and `Flt/Env`, which hide nothing a program misses, both directions being public; `Parse/Of` and `Parse/At`, whose invariant the type already states; and `Tui/Glyph`, whose cached width could be stated and gains nothing opened.
- **Private, and rightly.** Each codec's `ws()` and number grammar, which differ by format, as the decision's rejection of one grammar read by another states.
- **`Channel/push` and `take` answer the plain type of their two outcomes**, a `Bool` and an `Option`, and `try_push` and `try_take` a named induct of their three, `Push` and `Take`: one rule over both pairs, which the decision states.
- **A function no caller writes out waits for one**: `Vec/to_list` and `fold`, which `v.list` reads; `Try/map` and `Io/map`; `Bytes/starts_with` and `concat`; `List/append`; `Result/get`; `time/Duration/to_micros`; a `Str`'s length in bytes, which `Bytes/length(s.bytes)` spells; and a parser's position.
- **`tcp/resolve` answering an address a `connect` or a `listen` takes** is a capability no caller asks for.

## Peers

- **Rust** reviews every API against a written checklist: a conversion's prefix by its cost and ownership, arguments validated, a newtype for a distinction, a sealed trait ([API Guidelines](https://rust-lang.github.io/api-guidelines/checklist.html)); a conversion lives "on the most specific type involved" ([C-CONV-SPECIFIC](https://rust-lang.github.io/api-guidelines/predictability.html)). Its `from_str` answers a `Result` under the plain name, the exception Curios's text rule leaves out.
- **Lean 4** gives four suffixes one meaning each: `get` takes the proof, `get?` answers an `Option`, `get!` panics and `getD` takes a default ([its reference](https://lean-lang.org/doc/reference/4.36.0/Basic-Types/Optional-Values/)), and reads text by the same suffix: `String.toNat?` answers an `Option` ([its reference](https://lean-lang.org/doc/reference/4.20.0/Basic-Types/Strings/)).
- **F#** prefixes `try` to a function that answers an option ([Options](https://learn.microsoft.com/dotnet/fsharp/language-reference/options)).
- **Jane Street's Base** pairs `find` with `find_exn` throughout ([Uniformity of interface](https://blog.janestreet.com/core-principles-uniformity-of-interface/)), and OCaml's `Stdlib`, which left its conventions open, is the library it replaces ([a 2025 thread](https://discuss.ocaml.org/t/stdlib-vs-base-in-2025-beginner/16626)).
- **Swift** states one goal, clarity at the point of use ([API Design Guidelines](https://www.swift.org/documentation/api-design-guidelines)).
- **Go** repairs an API as a second package, `math/rand/v2`, since "mistakes in the original APIs … cannot be fixed compatibly" ([its blog](https://go.dev/blog/randv2)).
- **Elm 0.19** closed the code its packages reached into, and broke the programs that needed it ([its forum](https://discourse.elm-lang.org/t/native-code-in-0-19/826)): what a program reaches for is given a public form before the internal one is closed.

Where Curios differs: the plain form takes a proof that erases, so the form that cannot fail costs a caller nothing where the fact is at hand, and a literal discharges it where it is written; Rust's and Base's plain forms panic or raise.

## Stages

Each leaves `/std` building and its tests passing, and a sweep names the tracked files it rewrites.

1. **The conversions.** `/sys`'s four with the narrower type, in `curios-prelude-build/src/sys_module.rs`, `curios-surface/src/spelling.rs` and `curios-anf/src/print.rs`; the thirty-eight `try_`; `lit` as `of_str`; `Cli/of`; the hex digits. Check: the test of a conversion's answer.
2. **The spellings.** The search in text, `join`'s order, the `Bytes` shifts, `Date/diff`, `List/find_index`'s bound.
3. **One path, and the page.** `Cli/Parsed`, `http`'s builders, `Str/utf8`, `time`'s `whole`, `tcp/resolve`. Check: the one-path test.
4. **Written once.** `Parse/str`'s digits; `committed` out of `Parse/Error`; `List/first`, `Vec/get`, `Bytes/is_empty` and `Str/of_list`, with their callers.
5. **Documented.** The 202 names. Check: the documentation test.

## Verification and retirement

- The three tests over the record pass, with `/std`'s own, the compiler's and `curios-pipeline`'s `standard::tests`.
- Every program of `programs/`, the compiler's tests and the documents read the names that stand.
- Then this is deleted, its number left as a gap, with [`/std` is laid out by purity, subject and kind](../../../curios-prelude-build/README.md#std-is-laid-out-by-purity-subject-and-kind) stating *The rule*.
