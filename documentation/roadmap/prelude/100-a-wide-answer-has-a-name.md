# A wide answer has a name

**Adopted.** An answer of three members or more has a name: each member a line of its page, and the whole a witness to be compared, shown and hashed by. `/std` answers such records as tuples today, which have none of that, and a function that answers one becomes a function that answers a structure. It is taken before a release, since a program that takes such an answer apart by place stops compiling with it.

**Its next step is a delivery**, stage 1. It waits on nothing.

## What is wrong today

Counted on 2026-12-27. Outside `/std/tuple`, the library and `programs/` write 46 tuple types of three members or more, read one by one. Eleven stay as they are: the five answers of a `foreign` and what takes two of them, `Int/linear`'s `Fact`, whose values the elaborator writes, and four in tests. The other 35 are three kinds:

- **Seven are a type the library has.** `Str`'s `Leading` is an `At` and a character, `hop` answers what `skip` does, `occurrence` begins with what `next` answers, `Session`'s `Opening` is a `Decoded`, `Server`'s `decided` an `Option(Opened)`, `Node`'s `lone_stands` a `Stands`, and `Child`'s `exit_reply` a `Result`.
- **Three hold a member nobody reads.** `Tui`'s `fold` has tasks only where it quits, `lone_at` a third proof, and `Path/extension` a count.
- **Twenty-five are 14 structures with no name.** A program sees six of them, and the library alone the other eight.

What that costs whoever reads or calls one:

- **A member has no page.** `Proc/run` answers `{exit, stdout, stderr}`, and nothing says of `exit` what a structure's field would.
- **A labelled tuple has no witness.** It cannot be compared, shown or hashed, and the compiler's own advice is "name a struct for the labeled product".
- **Two of one shape are one type**, whatever each means.

## Settled

- **What reads one by its labels stays as it is**, `answer.stdout` being written alike of both. A program that takes one apart by place, `match Flt/try_to_decimal(f) | some((_, digits, _)) => …`, stops compiling, and names the fields instead.
- **The `foreign`s keep theirs**: a tuple there is the shape of the wire.

## Open

**The names**, asked of the user with each stage's list. Proposed for what a program sees: `Proc/Outcome { exit, stdout, stderr }`, `Flt/Decimal { negative, digits, exponent }`, `Str/At/Next` and `Str/At/Prev` for the four that step, `Tui/Input/Decoded` and `http/read/LineEnd`.

Peers agree that a wide one wants a name, and on no number: Elm [refuses a fourth member](https://github.com/elm/compiler/blob/master/compiler/src/Reporting/Error/Canonicalize.hs), "I recommend switching to records"; SwiftLint [warns at a third](https://github.com/realm/SwiftLint/blob/main/Source/SwiftLintBuiltInRules/Rules/Metrics/LargeTupleRule.swift), "Create a custom type instead"; a style guide for Python tells [an answer over five](https://github.com/wemake-services/wemake-python-styleguide/blob/master/wemake_python_styleguide/violations/complexity.py); FSharpLint's rule [ships off](https://github.com/fsprojects/FSharpLint/blob/master/docs/content/how-tos/rules/FL0051.md).

## Stages

1. **What is there already, and what nobody reads.** The seven answer the type the library has, and the three lose their member. Check: the library's tests pass with no edit but where one is built or taken apart by place.
2. **The structures a program sees.** The six, each field with its line of documentation, and the witnesses its use asks for. Check: as stage 1's, and a program that compares two `Proc/Outcome`.
3. **The library's own.** The eight: one `Interval` for the three of `Flt/digits`, `Fields`, `Ratio`, `Walk`, `Short`, `Occurrence`, `RequestLine` and `Decoding`. Check: as stage 1's.

## Verification and retirement

After each stage: the library's tests, the compiler's tests that name what moved, and the size of `programs/`' compiled output, which a structure in a tuple's place leaves as it was. Once the last stage lands, the rule that an answer of three members or more has a name goes to [`curios-prelude-build`'s README](../../../curios-prelude-build/README.md), and this file goes. The lint that tells the next one written is stage 3 of [A package chooses the conventions it is held to](../tooling/301-a-package-chooses-the-conventions-it-is-held-to.md); whichever of the two lands last turns it on in `/std`'s manifest.
