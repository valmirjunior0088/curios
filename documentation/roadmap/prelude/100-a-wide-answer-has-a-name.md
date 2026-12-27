# A wide answer has a name

**Adopted.** An answer of three members or more has a name: each member a line of its page, and the whole a type a witness can be declared of. `/std` answers such records as tuples today, which have neither, and a function that answers one becomes a function that answers a structure. It is taken before a release, since a program that takes such an answer apart by place stops compiling with it.

**Its next step is a delivery**, stage 1. It waits on nothing.

## What is wrong today

Counted on 2026-12-27 at `4b5bc4d9fe`. Outside `/std/tuple`, the library writes 47 tuple types of three members or more, and `programs/` none. Twelve stay as they are: the answers of six `foreign`s and what takes two of them, `Int/linear`'s `Fact`, whose values the elaborator writes, and four in tests. The other 35 are three kinds:

- **Seven are a type the library has.** `Str`'s `Leading` is an `At` and a character, `hop` answers what `skip` does, `occurrence` is handed what `next` answers and reads one proof off it, `Session`'s `Opening` is a `Decoded`, `Server`'s `decided` an `Option(Opened)`, `Node`'s `lone_stands` a `Stands`, and `Child`'s `exit_reply` a `Result`.
- **Three hold a member nobody reads.** `Tui`'s `fold` has tasks only where it quits, `lone_at` a third proof, and `Path/extension` a count.
- **Twenty-five are 14 structures with no name.** A program sees six of them, and the library alone the other eight.

What that costs whoever reads or calls one:

- **A member has no page.** `Proc/run` answers `{exit, stdout, stderr}`, and nothing says of `exit` what a structure's field would.
- **A labelled tuple has no witness.** `==` at two answers of `{exit: Nat, out: Nat, err: Nat}` is refused, "no witness", and the compiler's own advice is "name a struct for the labeled product". Control: over a structure of the three with `satisfy Eql(Outcome) { .. }` it runs.
- **Two of one shape are one type**, whatever each means.

## Settled

- **The names a program sees**: `Proc/Outcome { exit, stdout, stderr }`, `Flt/Decimal { negative, digits, exponent }`, `Str/At/Next` and `Str/At/Prev` for the four that step, `Tui/Input/Decoded` and `http/read/LineEnd`.
- **`Flt/of_decimal` takes a `Decimal`**, as `try_to_decimal` answers one, since a conversion `of_T` builds from a `T`. It is the parts a float is written with and no number type: `10` at exponent nought and `1` at exponent one are two. `Json/Number` is no substitute, being held one way, its digits text, and with no sign on a zero.
- **What reads one by its labels stays as it is**, `answer.stdout` being written alike of both. A program that takes one apart by place, `let (exit, out, err) = Proc/run(p, 0x[])!;`, stops compiling, and names the fields instead.
- **A proof among the members is a hidden field**, so the prover fills it where it can, and it takes no room at run time.
- **A witness is declared where a use asks for one**: equality of an `Outcome`, a `Decimal` and a `Decoded`, the last two spelled besides. `Next`, `Prev` and `LineEnd` have none until something compares one.
- **The `foreign`s keep theirs**: a tuple there is the shape of the wire.

## What peers do

They agree that a wide one wants a name, and on no number: Elm [refuses a fourth member](https://github.com/elm/compiler/blob/master/compiler/src/Reporting/Error/Canonicalize.hs), "I recommend switching to records"; SwiftLint [warns at a third](https://github.com/realm/SwiftLint/blob/main/Source/SwiftLintBuiltInRules/Rules/Metrics/LargeTupleRule.swift), "Create a custom type instead"; a style guide for Python tells [an answer over five](https://github.com/wemake-services/wemake-python-styleguide/blob/master/wemake_python_styleguide/violations/complexity.py); FSharpLint's rule [ships off](https://github.com/fsprojects/FSharpLint/blob/master/docs/content/how-tos/rules/FL0051.md).

Of these very records, Rust's [`Output`](https://doc.rust-lang.org/std/process/struct.Output.html) is `status`, `stdout` and `stderr`, a name `Proc` gives a stream already; Python's [`as_tuple`](https://docs.python.org/3/library/decimal.html) answers `DecimalTuple(sign, digits, exponent)`, and `Decimal` is built from the same three; and Rust reads a float's digits from one record, [`Decoded`](https://doc.rust-lang.org/src/core/num/imp/flt2dec/decoder.rs.html), as `Interval` below is.

## What was measured

Over a copy of the library with every stage written, by the compiler built from the same sources: no error, no lint, and all 468 of its tests pass; the count leaves the twelve. In user instructions, the least of three runs or more: splitting, escaping and decoding a text, and reading a float, take what they took. Printing 100,000 floats takes 5.73 G where it took 5.69 G. With `generate` handed the `Interval` whole it took 5.91 G, so it keeps the parameters it has.

## Stages

1. **What is there already, and what nobody reads.** The seven answer the type the library has, and the three lose their member. `occurrence` takes the proof that its needle holds a character. Check: the library's tests pass with no edit, and the compiler's that walk or search a text.
2. **The structures a program sees.** The six, each field with its line of documentation, their witnesses, and `Flt/of_decimal` over a `Decimal`. Check: as stage 1's; a program that compares two `Proc/Outcome`; and `Flt/of_decimal` of what `Flt/try_to_decimal` answers is the float it was asked of, zeros of both signs among them.
3. **The library's own.** The eight: one `Interval` for the three of `Flt/digits`, `Fields`, `Ratio`, `Walk`, `Short`, `Occurrence`, `RequestLine` and `Decoding`. Check: as stage 1's.

## Verification and retirement

After each stage: the library's tests, the compiler's tests that name what moved, and the size of `programs/`' compiled output, read before and after. A proof that was a tuple's member leaves the output, and nothing else there grows. Once the last stage lands, the rule that an answer of three members or more has a name goes to [`curios-prelude-build`'s README](../../../curios-prelude-build/README.md), the entry on [a proof in a tuple](../compilation/000-findings.md) stops naming `http/read`'s `Found`, and this file goes. The lint that tells the next one written is stage 3 of [A package chooses the conventions it is held to](../tooling/301-a-package-chooses-the-conventions-it-is-held-to.md), which then turns it on in `/std`'s manifest itself.
