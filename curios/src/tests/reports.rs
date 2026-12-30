//! What a refusal's report says and where it points, for refusals `tests::rules` holds as patterns over the checker's error: a report is read by a person, so its words and its caret are claims of their own, which no pattern over an error states.

use {crate::test_support::*, curios_common::fill};

// The refusal names the declaration by the keyword it is written with and stands at the field's type, spelling the field as it is written: a superclass edge under `use`, a labeled field by its label, and a method or field written as a signature over the whole of it.
#[test]
fn an_informative_field_is_reported_as_written_at_its_type() {
    for (source, words, place) in [
        (
            "use /std/{Show}\nconcept Carry(A: Type): Prop { use Show(A), }\n/std/print(\"no\")\n",
            "the concept `Carry` is declared at `Prop`\n│  its field `use Show(A)` is no proposition\n│  every field of a `Prop` concept is a proposition\n",
            "│  2 │ concept Carry(A: Type): Prop { use Show(A), }\n│    │                                    ^^^^^^^",
        ),
        (
            "use /std/{Nat}\nuse /std/Bool/{True}\npub struct Bad: Prop { first: True, value: Nat, }\n/std/print(\"no\")\n",
            "the struct `Bad` is declared at `Prop`\n│  its field `value: Nat` is no proposition\n│  every field of a `Prop` struct is a proposition\n",
            "│  3 │ pub struct Bad: Prop { first: True, value: Nat, }\n│    │                                            ^^^",
        ),
        (
            "use /std/{Nat}\nconcept Bad(A: Type): Prop { get(A) -> Nat, }\n/std/print(\"no\")\n",
            "the concept `Bad` is declared at `Prop`\n│  its field `get: (A) -> Nat` is no proposition\n│  every field of a `Prop` concept is a proposition\n",
            "│  2 │ concept Bad(A: Type): Prop { get(A) -> Nat, }\n│    │                              ^^^^^^^^^^^^^",
        ),
        (
            "use /std/{Nat}\npub struct Bad: Prop { get(Nat) -> Nat, }\n/std/print(\"no\")\n",
            "the struct `Bad` is declared at `Prop`\n│  its field `get: (Nat) -> Nat` is no proposition\n│  every field of a `Prop` struct is a proposition\n",
            "│  2 │ pub struct Bad: Prop { get(Nat) -> Nat, }\n│    │                        ^^^^^^^^^^^^^^^",
        ),
    ] {
        let report = error(source);
        assert!(report.contains(words), "expected the words:\n{report}");
        assert!(report.contains(place), "expected the place:\n{report}");
    }
}

/// A witness refusal is located at the concept application the author wrote, under a telescope as without one.
///
/// A `satisfy` block has no name, so its declared type is the only thing a caret can point at — and that type is synthesized during lowering (`witness_concept_application`), which carries the application's span — without it, every duplicate, orphan, unkeyable and irregular-premise refusal would arrive with no line at all, naming only a module that may hold a dozen witnesses. Under a telescope the declared type is a `FuncType` built around the application, so it carries the span too.
#[test]
fn a_witness_refusal_is_located_at_its_concept_application() {
    let telescoped = error(
        r#"
        use /std/{Str, Show, List}
        satisfy (@A : Type, use Show(A)) -> Show(List(A)) {
            show(v) => "l"
        }
        /std/Io/pure(())
        "#,
    );
    assert!(telescoped.contains("orphan witness"), "{telescoped}");
    assert!(telescoped.contains("-> Show(List(A)) {"), "{telescoped}");

    // The nullary form, whose declared type *is* the application.
    let bare = error(
        r#"
        use /std/{Str, Show, Nat}
        satisfy Show(Nat) {
            show(n) => "n"
        }
        /std/Io/pure(())
        "#,
    );
    assert!(bare.contains("orphan witness"), "{bare}");
    assert!(bare.contains("satisfy Show(Nat) {"), "{bare}");
}

// An operation that is another's operand reports its own refusal at itself: its operator's bound, which nothing in a chain discharges, is placed at the operation written for it, on either side of the operator it stands beside, as it is where it stands alone.
#[test]
fn an_operations_bound_is_reported_at_the_operation_inside_a_chain() {
    for (source, place) in [
        (
            "use /std/{Bool, Nat}\ndef f(x: Nat) -> Bool =>\n    10 / x > 1;\n/std/print(\"no\")\n",
            "│  3 │     10 / x > 1;\n│    │     ^^^^^^",
        ),
        (
            "use /std/{Bool, Nat}\ndef f(x: Nat) -> Bool =>\n    1 < 10 / x;\n/std/print(\"no\")\n",
            "│  3 │     1 < 10 / x;\n│    │         ^^^^^^",
        ),
        (
            "use /std/{Nat}\ndef f(x: Nat) -> Nat =>\n    10 / x;\n/std/print(\"no\")\n",
            "│  3 │     10 / x;\n│    │     ^^^^^^",
        ),
    ] {
        let report = error(source);
        assert!(
            report.contains("the bound of the `/` operator was not discharged"),
            "expected the bound's refusal:\n{report}"
        );
        assert!(report.contains(place), "expected the place:\n{report}");
    }
}

// A value that reads itself outside a lambda is reported in one text whichever stage meets it: the elaborator where the value is a proof, which erasure deletes and so never reads, and erasure where it is data. Each notes the value's declaration and stands in its initializer, which here is the read of itself.
#[test]
fn an_evaluation_cycle_reads_alike_whichever_stage_meets_it() {
    for (source, place) in [
        (
            "use /std/Bool/{True}\ndef v: True = v;\n/std/print(\"\")\n",
            "│  2 │ def v: True = v;\n│    │               ^",
        ),
        (
            "use /std/{Nat}\ndef v: Nat = v;\n/std/print(Nat/to_str(v))\n",
            "│  2 │ def v: Nat = v;\n│    │              ^\n│\n└─ [error] 2:14",
        ),
    ] {
        let report = error(source);
        assert!(
            report.contains("evaluation cycle\n│  `v` evaluates itself as it is initialized\n│  a value may mention itself only under a lambda\n│  there it is computed the first time it is read\n"),
            "expected the words:\n{report}"
        );
        assert!(
            report.contains("├─ `v` is declared here"),
            "expected the note:\n{report}"
        );
        assert!(report.contains(place), "expected the place:\n{report}");
    }
}

// A value whose initializer calls a function that reads it is refused as the cycle it is, in words that fit a mention already under a function: that call runs before the value exists. A function no statement names is shown where it is written, a named one by its name with no note, and several values are said in the plural.
#[test]
fn an_evaluation_cycle_through_a_call_says_that_the_call_runs_first() {
    for (source, words, shown) in [
        (
            "use /std/{Nat}\ndef apply(g: () -> Nat) -> Nat => g() + 1;\ndef looped: Nat = apply(() => looped);\n/std/print(Nat/to_str(looped))\n",
            "evaluation cycle\n│  `looped` evaluates itself through a call to a function written in place as it is initialized\n│  that call runs before `looped` exists\n│  a value may mention itself only under a lambda\n│  nothing may call that lambda before the value exists\n",
            "│  3 │ def looped: Nat = apply(() => looped);\n│    │                         ^^^^^^^^^^^^\n│\n├─ the function is written here; 3:25\n",
        ),
        (
            "use /std/{Nat}\ndef apply(g: () -> Nat) -> Nat => g() + 1;\ndef thunk() -> Nat => looped;\ndef looped: Nat = apply(thunk);\n/std/print(Nat/to_str(looped))\n",
            "evaluation cycle\n│  `looped` evaluates itself through a call to `thunk` as it is initialized\n│  that call runs before `looped` exists\n│  a value may mention itself only under a lambda\n│  nothing may call that lambda before the value exists\n",
            "│  4 │ def looped: Nat = apply(thunk);\n│    │                   ^^^^^^^^^^^^\n│\n└─ [error] 4:19",
        ),
        (
            "use /std/{Nat}\ndef f() -> Nat => b;\ndef g() -> Nat => a;\ndef a: Nat = f() + 1;\ndef b: Nat = g() + 1;\n/std/print(Nat/to_str(a))\n",
            "evaluation cycle\n│  `a` and `b` evaluate each other through calls to `f` and `g` as they are initialized\n│  those calls run before the values exist\n│  values may mention one another only under a lambda\n│  nothing may call that lambda before they exist\n",
            "│  4 │ def a: Nat = f() + 1;\n│    │              ^^^^^^^\n│\n└─ [error] 4:14",
        ),
    ] {
        let report = error(source);
        assert!(report.contains(words), "expected the words:\n{report}");
        assert!(report.contains(shown), "expected what is shown:\n{report}");
    }
}

// A goal stands where its `?` was written, which its birth records, whatever term it is later read in: the whole argument of a method named by its path, hidden or not, and a structure former's parameter, whose call is made as what it reduces to. Read off the term it was met in, each stood at the definition holding it.
#[test]
fn a_goal_stands_where_its_question_mark_was_written() {
    for (declared, written) in [
        (
            "",
            "def twice(a: Nat) -> Nat => /std/ops/Add/add(@Nat, a, ?);",
        ),
        (
            "",
            "def half(a: Nat) -> Nat => match a > 0 | true => /std/ops/Div/div(@Nat, a, a, @?) | false => 0 end;",
        ),
        (
            "struct Pair(A: Type, B: Type): Type { fst: A, snd: B }",
            "def first(a: Nat) -> Nat => let p: Pair(?, Nat) = Pair { fst = a, snd = a }; p.fst;",
        ),
    ] {
        let report = error(&fill!(
            "use /std/{Nat} ${declared}\n${written}\n/std/Io/pure(())\n",
            declared,
            written
        ));
        let column = written.find('?').expect("a goal is written") + 1;
        assert!(
            report.contains(&format!("[goal] 2:{column}")),
            "{written}: {report}"
        );
    }
}

// One refusal of each kind a reader meets as they write, raised once, with its words and where it points: the headline names the fault, each fact speaks of what the reader wrote, and the caret stands on it. Each kind's own rule has a test of its own; this one holds the whole of what each says, so a change to any is seen here.
#[test]
fn each_refusal_kind_reads_as_its_reader_wrote_at_its_place() {
    for (source, words, place) in [
        // Repeated field.
        (
            "use /std/{Nat}\nstruct Point: Type { x: Nat, y: Nat }\ndef p: Point = Point { x = 1, x = 2, y = 3 };\n/std/print(\"\")\n",
            "repeated field\n│  `x` is written twice\n│  the fields of `Point` are written in their order, each once\n│  order: `x`, `y`\n",
            "│  3 │ def p: Point = Point { x = 1, x = 2, y = 3 };\n│    │                               ^",
        ),
        // Field out of order.
        (
            "use /std/{Nat}\nstruct Point: Type { x: Nat, y: Nat }\ndef p: Point = Point { y = 2, x = 1 };\n/std/print(\"\")\n",
            "field out of order\n│  `x` is written after a field declared after it\n│  the fields of `Point` are written in their order, each once\n│  order: `x`, `y`\n",
            "│  3 │ def p: Point = Point { y = 2, x = 1 };\n│    │                               ^",
        ),
        // Mark mismatch.
        (
            "use /std/{Nat}\nstruct Point: Type { x: Nat, y: Nat }\ndef p: Point = Point { @x = 1, y = 2 };\n/std/print(\"\")\n",
            "mark mismatch\n│  `x` is a plain field of `Point`\n│  a plain field is written with no mark\n│  write it `x = ...`\n",
            "│  3 │ def p: Point = Point { @x = 1, y = 2 };\n│    │                         ^",
        ),
        // Method count mismatch.
        (
            "use /std/{Nat, Show}\nstruct Point: Type { x: Nat }\nsatisfy Show(Point) { }\n/std/print(\"\")\n",
            "method count mismatch\n│  `Show` has 1 method\n│  written: 0\n│  missing: `show`\n",
            "│  3 │ satisfy Show(Point) { }\n│    │         ^^^^^^^^^^^",
        ),
        // Not a function.
        (
            "use /std/{Nat, Fmt}\nFmt/print(\"%\\n\")(1)(2)\n",
            "not a function\n│  applied: a term of type `/std/Io({})`, which takes no argument\n",
            "│  2 │ Fmt/print(\"%\\n\")(1)(2)\n│    │ ^^^^^^^^^^^^^^^^^^^^^^",
        ),
        // Type mismatch between a premise's operator and the carrier's own function, written apart.
        (
            "use /std/{Nat, Eq}\nuse /std/ops/{Add}\npub def which(use Add(Nat), a: Nat, b: Nat) -> Eq()(a + b, Nat/add(a, b)) => Eq/refl();\n/std/print(\"\")\n",
            "type mismatch\n│  inferred: `Eq(@Nat)(a + b, a + b)`\n│  expected: `Eq(@Nat)(a + b, Nat/add(a, b))`\n",
            "Eq/refl();",
        ),
        // No witness for a closing function.
        (
            "use /std/{Nat, Fmt}\nFmt/print(\"% and %\\n\")(1)\n",
            "no witness\n│  wanted: `/std/Program((@A: Type, use /std/Show(A), a: A) -> /std/Io({}))`\n│  a program ends in an action, such as an `Io({})`\n│  a `Program` witness is what runs it\n│  this one's type is `(@A: Type, use /std/Show(A), a: A) -> /std/Io({})`\n│  it is a function still to be called with what it takes\n",
            "│  2 │ Fmt/print(\"% and %\\n\")(1)\n│    │ ^^^^^^^^^^^^^^^^^^^^^^^^^",
        ),
        // Type mismatch at a bang.
        (
            "use /std/{Nat, Io}\ndef both() -> Io({}) =>\n    let x = 1!;\n    Io/pure(());\nboth()\n",
            "type mismatch\n│  inferred: `Nat`\n│  expected: `Io(?)`\n",
            "│  3 │     let x = 1!;\n│    │             ^",
        ),
        // Undetermined type.
        (
            "use /std/{Io, Str, Bool, Nat}\nconcept Joint(T: Type, R: Type): Type {\n    run(T) -> Io(R),\n}\nsatisfy (@A: Type, @B: Type, @C: Type) -> Joint({Io(A), Io(B), Io(C)}, {A, B, C}) {\n    run(t) =>\n        let (x, (y, z)) = Io/both(t.0, Io/both(t.1, t.2))!;\n        Io/pure((x, y, z)),\n}\ndef all_of(@T: Type, @R: Type, use Joint(T, R), actions: T) -> Io(R) =>\n    Joint/run(actions);\ndef execute() -> Io({}) =>\n    let (n, s, b) = all_of((Io/pure(7), Io/pure(\"seven\"), Io/pure(true)))!;\n    Io/pure(());\nexecute()\n",
            "undetermined type\n│  a tuple pattern of 3 fields takes apart a value whose type is not known here\n│  write the type where the value is bound: `let x: {A, B} = ...;`\n│  then take `x` apart\n",
            "│  13 │     let (n, s, b) = all_of((Io/pure(7), Io/pure(\"seven\"), Io/pure(true)))!;\n│     │         ^^^^^^^^^",
        ),
        // Declaration cycle.
        (
            "induct Tree: Type | leaf() | node(Forest) end\ndef Forest: Type = Tree;\n/std/print(\"\")\n",
            "declaration cycle\n│  `Tree` and `Forest` need one another\n│  each reads another before it can be checked, so none can be first\n│  `Tree` names `Forest`\n│  `Forest` names `Tree`\n│  definitions and witnesses may need one another\n│  types may too, where all are of one kind\n│  a type and a definition or a witness may not\n",
            "│  2 │ def Forest: Type = Tree;\n│    │     ^^^^^^",
        ),
        // Undischarged bound under guards.
        (
            "use /std/{Nat, List}\ndef pick(xs: List(Nat), i: Nat) -> Nat =>\n    match i <= List/length(xs) | true => List/get(xs, i) | false => 0 end;\n/std/print(\"\")\n",
            "undischarged bound\n│  the bound `ok` of `List/get` was not discharged\n│  nothing discharged `/std/Bool/Holds(i < List/length(xs))`\n│  it does not follow from the facts in scope:\n│    a guard, `i <= List/length(xs)`\n│  it fails at:\n│    `i = 0`\n│    `List/length(xs) = 0`\n│  guard the call with `i < List/length(xs)`\n│  or supply it explicitly, `List/get(@...)`\n",
            "│  3 │     match i <= List/length(xs) | true => List/get(xs, i) | false => 0 end;\n│    │                                          ^^^^^^^^^^^^^^^",
        ),
        // Undischarged bound of an operator.
        (
            "use /std/{Nat}\ndef share(total: Nat, people: Nat) -> Nat => total / people;\n/std/print(\"\")\n",
            "undischarged bound\n│  the bound of the `/` operator was not discharged\n│  nothing discharged `/std/ops/Div/Ok(people)`\n│  it fails at `people = 0`\n│  an operator takes no written arguments\n│  guard the operation with `people != 0`\n│  or call `/std/ops/Div/div(@T, a, b, @proof)`\n",
            "│  2 │ def share(total: Nat, people: Nat) -> Nat => total / people;\n│    │                                              ^^^^^^^^^^^^^^",
        ),
        // Undischarged bound over a disequality, written back as the `!=` that elaborates to its negation.
        (
            "use /std/{Nat}\nuse /std/Bool/{Holds}\ndef needs(b: Nat, @_: Holds(b != 0)) -> Nat => b;\ndef call(b: Nat) -> Nat => needs(b);\n/std/print(\"\")\n",
            "undischarged bound\n│  the bound of `needs` was not discharged\n│  nothing discharged `Holds(b != 0)`\n│  it fails at `b = 0`\n│  guard the call with `b != 0`\n│  or supply it explicitly, `needs(@...)`\n",
            "│  4 │ def call(b: Nat) -> Nat => needs(b);\n│    │                            ^^^^^^^^",
        ),
        // Undischarged bound over `>`, written back as the `<` over the operands swapped that it elaborates to.
        (
            "use /std/{Nat}\nuse /std/Bool/{Holds}\ndef needs(b: Nat, @_: Holds(b > 3)) -> Nat => b;\ndef call(b: Nat) -> Nat => needs(b);\n/std/print(\"\")\n",
            "undischarged bound\n│  the bound of `needs` was not discharged\n│  nothing discharged `Holds(3 < b)`\n│  it fails at `b = 0`\n│  guard the call with `3 < b`\n│  or supply it explicitly, `needs(@...)`\n",
            "│  4 │ def call(b: Nat) -> Nat => needs(b);\n│    │                            ^^^^^^^^",
        ),
        // Undischarged bound of `prove()`, whose proof is what its author asked for.
        (
            "use /std/{Nat, prove}\nuse /std/Bool/{Holds}\ndef low(n: Nat) -> Holds(n <= 3) => prove();\n/std/print(\"\")\n",
            "undischarged bound\n│  nothing discharged `Holds(n <= 3)`\n│  it fails at `n = 4`\n│  guard the call with `n <= 3`\n│  or write a proof in place of the call\n",
            "│  3 │ def low(n: Nat) -> Holds(n <= 3) => prove();\n│    │                                     ^^^^^^^",
        ),
        // Undischarged bound over a product, which the search reads as an unknown of its own.
        (
            "use /std/{Nat}\nuse /std/Bool/{Holds}\ndef small(x: Nat, y: Nat, @_: Holds(x * y <= 10)) -> Nat => x;\ndef call(x: Nat, y: Nat) -> Nat => small(x, y);\n/std/print(\"\")\n",
            "undischarged bound\n│  the bound of `small` was not discharged\n│  nothing discharged `Holds(x * y <= 10)`\n│  the search finds no proof, and no values under which it fails\n│  it reads a product of unknowns as an unknown of its own\n│  supply it explicitly, `small(@...)`\n",
            "│  4 │ def call(x: Nat, y: Nat) -> Nat => small(x, y);\n│    │                                    ^^^^^^^^^^^",
        ),
        // Argument count mismatch.
        (
            "use /std/{Nat}\ndef double(n: Nat) -> Nat => n + n;\ndef four: Nat = double(1, 2);\n/std/print(\"\")\n",
            "argument count mismatch\n│  written: 2\n│  `double` takes 1 argument\n",
            "│  3 │ def four: Nat = double(1, 2);\n│    │                 ^^^^^^^^^^^^",
        ),
        // Argument count mismatch of too few, which says what was left out.
        (
            "use /std/{Nat}\ndef area(width: Nat, height: Nat) -> Nat => width * height;\ndef wide: Nat = area(3);\n/std/print(\"\")\n",
            "argument count mismatch\n│  written: 1\n│  `area` takes 2 arguments\n│  missing: `height`\n",
            "│  3 │ def wide: Nat = area(3);\n│    │                 ^^^^^^^",
        ),
        // Surplus member.
        (
            "use /std/{Nat}\ndef double(n: Nat) -> Nat => n + n;\ndef two: Nat = double(@1);\n/std/print(\"\")\n",
            "surplus member\n│  `double` takes no `@` argument\n│  write it with no mark\n",
            "│  3 │ def two: Nat = double(@1);\n│    │                        ^",
        ),
        // No witness for a sequenced action.
        (
            "use /std/{Nat, Io, Option}\ndef wrap() -> Option(Nat) => let n = Io/pure(1)!; Option/some(n);\n/std/print(\"\")\n",
            "no witness\n│  wanted: `/std/ops/Monad/Lift(Io, Option)`\n│  needed to sequence an `Io` action in this `Option` region\n│  a region whose own type is `Io` sequences it\n",
            "│  2 │ def wrap() -> Option(Nat) => let n = Io/pure(1)!; Option/some(n);\n│    │                                      ^^^^^^^^^^",
        ),
        // An action of another monad where no `!` runs it, between two an edge joins.
        (
            "use /std/{Io, Test}\ndef wrap(a: Io({})) -> Test({}) => a;\n/std/print(\"\")\n",
            "monad mismatch\n│  action: `Io({})`\n│  expected: `Test({})`\n│  an action of another monad is embedded only where a `!` runs it\n│  write `Monad/lift(action)` to embed it here\n│  which resolves the declared edge, or reports the one to declare\n",
            "│  2 │ def wrap(a: Io({})) -> Test({}) => a;\n│    │                                    ^",
        ),
        // An action that may fail where one that cannot is expected, which no edge joins.
        (
            "use /std/{Str, Result, Io}\ndef wrap(t: Io/Try(Str, {})) -> Io({}) => t;\n/std/print(\"\")\n",
            "monad mismatch\n│  action: `Io/Try(Str, {})`\n│  expected: `Io({})`\n│  `Io/Try/run` makes it an `Io(Result(Str, {}))`\n",
            "│  2 │ def wrap(t: Io/Try(Str, {})) -> Io({}) => t;\n│    │                                           ^",
        ),
        // A run between single quotes.
        (
            "use /std/{Str}\ndef s: Str = 'hello';\n/std/print(s)\n",
            "syntax error\n│  a character literal holds one character\n│  a string is written between double quotes, `\"...\"`\n",
            "│  2 │ def s: Str = 'hello';\n│    │              ^^",
        ),
        // No such field.
        (
            "use /std/{Nat, List}\ndef count(xs: List(Nat)) -> Nat => xs.len();\n/std/print(\"\")\n",
            "no such field\n│  `.len` reads a field, and a `List(Nat)` has none\n",
            "│  2 │ def count(xs: List(Nat)) -> Nat => xs.len();\n│    │                                    ^^^^^^",
        ),
        // Unknown field read off a value, told as one a literal writes is.
        (
            "use /std/{Str, Nat}\nstruct User: Type { name: Str, age: Nat }\ndef shown(user: User) -> Str => user.nmae;\n/std/print(\"\")\n",
            "unknown field\n│  `User` has no field `nmae`\n│  fields in order: `name`, `age`\n",
            "│  3 │ def shown(user: User) -> Str => user.nmae;\n│    │                                 ^^^^^^^^^",
        ),
        // Not a concept.
        (
            "use /std/{Nat}\nsatisfy Nat(Nat) { }\n/std/print(\"\")\n",
            "not a concept\n│  `Nat(Nat)` applies a head that is no concept\n│  a `satisfy` names its concept, as in `satisfy Show(Point) { ... }`\n",
            "│  2 │ satisfy Nat(Nat) { }\n│    │         ^^^^^^^^",
        ),
        // Ambiguous witness.
        (
            "use /std/{Str, Show}\nconcept Pretty(T: Type): Type { use Show(T), }\nconcept Loud(T: Type): Type { use Show(T), }\npub def say(@T: Type, use Pretty(T), use Loud(T), x: T) -> Str => Show/show(x);\n/std/print(\"\")\n",
            "ambiguous witness\n│  wanted: `Show(T)`\n│  two premises hold it as a superclass, neither nearer than the other\n│  they are `use Pretty(T)` and `use Loud(T)`\n│  both paths reach `Show(T)`\n",
            "│  4 │ pub def say(@T: Type, use Pretty(T), use Loud(T), x: T) -> Str => Show/show(x);\n│    │                                                                   ^^^^^^^^^^^^",
        ),
        // No witness for an argument.
        (
            "use /std/{Nat, Fmt}\nstruct Point: Type { x: Nat, y: Nat }\nFmt/print(\"%\\n\")(Point { x = 1, y = 2 })\n",
            "no witness\n│  wanted: `/std/Show(Point)`\n│  needed by `Fmt/print` for this argument\n",
            "│  3 │ Fmt/print(\"%\\n\")(Point { x = 1, y = 2 })\n│    │                  ^^^^^^^^^^^^^^^^^^^^^^",
        ),
        // Shape mismatch.
        (
            "use /std/{Nat}\ndef pick(p: {Nat, Nat}) -> Nat =>\n    match p | (a, b) => a | (a, b, c) => b end;\n/std/print(\"\")\n",
            "shape mismatch\n│  the arms' patterns disagree on shape in one column\n│  one arm takes apart a tuple of 2 fields, another a tuple of 3 fields\n",
            "│  3 │     match p | (a, b) => a | (a, b, c) => b end;\n│    │     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",
        ),
    ] {
        let report = error(source);
        assert!(report.contains(words), "expected the words:\n{report}");
        assert!(report.contains(place), "expected the place:\n{report}");
    }
}

// A missing case's report names the facts read where the case stands, beneath the value no arm matches, and reads as it did before facts were asked where none was read. The first program is the refusal of `a_truth_value_the_facts_refute_is_left_unwritten`, the second that of `an_elimination_must_enumerate_its_constructors`, both of `tests::rules::coverage`.
#[test]
fn a_missing_case_reports_the_facts_it_read_and_none_where_it_read_none() {
    let refuted = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def clamp(n: Nat, @q: Holds(n <= 30)) -> Nat =>
            match n > 20
            | false => n
            end;

        /std/print(Nat/to_str(clamp(4)))
        "#,
    );
    assert!(
        refuted.contains("no arm matches `true`")
            && refuted.contains("the facts in scope do not refute each other:")
            && refuted.contains("n <= 30"),
        "{refuted}"
    );

    let plain = error(
        r#"
        use /std/{Nat, Option}

        def f(o: Option(Nat)) -> Nat =>
            match o
            | some(x) => x
            end;

        /std/print(Nat/to_str(f(Option/some(5))))
        "#,
    );
    assert!(
        plain.contains("no arm matches `none()`")
            && !plain.contains("facts in scope")
            && !plain.contains("the search"),
        "{plain}"
    );
}

// A report writes a term inside an arm as a program writes it there, under what the arm solves of a field: under `h`'s match, `k(p)` reduces to `1` since `p.x` is `3`, which no fact in scope states, so the bound `one` asks is filled again where the reader stands and left out of what the report shows. The match stands there twice, the outer one what `h` says of `p.x`, written ahead of the program's own.
#[test]
fn a_report_writes_an_arm_under_what_it_solves_of_a_field() {
    let report = error(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}

        struct P: Type { x: Nat, y: Nat }

        def k(p: P) -> Nat => match p.x | 3 => 1 | _ => 0 end;

        def one(n: Nat, @_: Holds(n == 1)) -> Nat => n;

        def shown(p: P, h: Eq()(p.x, 3)) -> Nat =>
            let _: Eq()(match h | refl() => one(k(p)) end, 2) = Eq/refl();
            0;

        /std/print("ok")
        "#,
    );

    assert!(
        report.contains("match h | refl(@_) => one(k(p)) end, 2)"),
        "{report}"
    );
}

// A redex whose argument two arms use is shown as it is held where that argument holds a match, so a report over a nest of them says each level as often as the one beneath it, whether the call around each has a hidden argument or none: twice the levels are under three times the calls, where a copy an arm would make them sixty-four times as many.
#[test]
fn a_report_over_a_nest_of_redexes_grows_by_its_levels() {
    for call in ["w", "same"] {
        let calls = |depth: usize| {
            let nested = (0..depth).fold("n".to_string(), |inner, _| {
                format!("{call}(((t: Nat) => match b | true => t | false => t end)({inner}))")
            });
            error(&fill!(
                r#"
                use /std/{Nat, Bool, Eq}
                def w(a: Nat) -> Nat => a;
                def same(@A: Type, a: A) -> A => a;
                def shown(b: Bool, n: Nat) -> Nat =>
                    let _: Eq()(${nested}, 2) = Eq/refl();
                    0;
                /std/print("ok")
                "#,
                nested = nested
            ))
            .matches(&format!("{call}("))
            .count()
        };

        let (six, twelve) = (calls(6), calls(12));
        assert!(
            twelve < 3 * six,
            "`{call}`: {six} calls at 6 levels, {twelve} at 12"
        );
    }
}

// `&&` and `||` are each a match on their left side, and `!=` a function of `/std` that unfolds to one: a report writes the match by the operator, a program's own among them, and one whose arm needs the case it is of too, which the operator's right side has.
#[test]
fn a_report_writes_a_match_by_the_operator_that_unfolds_to_it() {
    for (decision, written) in [
        ("match x | true => y | false => false end", "x && y"),
        ("match x | true => true | false => y end", "x || y"),
        ("match n == 0 | true => false | false => true end", "n != 0"),
        (
            "match n < List/length(xs) | true => List/get(xs, n) == 0 | false => false end",
            "n < List/length(xs) && List/get(xs, n) == 0",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Bool, List, Eq}
            def shown(x: Bool, y: Bool, n: Nat, xs: List(Nat)) -> Eq()(${decision}, true) =>
                Eq/refl();
            /std/print("ok")
            "#,
            decision
        ));
        assert!(
            report.contains(&format!("│  `{written}` and `true` differ\n")),
            "{report}"
        );
    }
}

// A comparison goes on through the match an operator unfolds to, which a report writes by the operator, so two conditions that differ in one operand are told by that operand. A predicate that recurses through the operator is told by its calls at the step after the one written, where a comparison that meets the pair again stops.
#[test]
fn a_report_names_the_operand_two_conditions_part_at() {
    for (left, right, parted) in [
        ("a != 0 && b != 0", "a != 0 && c != 0", "`b` and `c` differ"),
        ("a == 0 || b == 0", "a == 0 || c == 0", "`b` and `c` differ"),
        ("a != 0", "b != 0", "`a` and `b` differ"),
        (
            "Bool/not(p(a))",
            "Bool/not(p(b))",
            "`a` and `b` differ, with `Bool/not` unfolded",
        ),
        (
            "every([1, 2, 3, b], p)",
            "every([1, 2, 3, c], p)",
            "`every([2, 3, b], p)` and `every([2, 3, c], p)` differ, with `every` unfolded",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Bool, List, Eq}
            def every(xs: List(Nat), p: (Nat) -> Bool) -> Bool =>
                match xs | [] => true | [x, ..rest] => p(x) && every(rest, p) end;
            def shown(a: Nat, b: Nat, c: Nat, p: (Nat) -> Bool) -> Eq()(${left}, ${right}) =>
                Eq/refl();
            /std/print("ok")
            "#,
            left,
            right
        ));
        assert!(report.contains(&format!("│  {parted}\n")), "{report}");
    }
}

// Computing a comparison takes a number off both of its sides, and comparing two sums takes one off both, so what is left may hold a number nobody wrote: `f(n) < 2` comes to `f(n) <= 1`. The report tells the two sides in the numbers their author wrote. Controls: an operand both sides hold as written is told alone, and a sum of two numbers is told as what it comes to.
#[test]
fn a_report_tells_two_sides_in_the_numbers_their_author_wrote() {
    for (left, right, parted) in [
        ("f(n) < 2", "true", "`f(n) < 2` and `true` differ"),
        ("n + 3 <= 5", "true", "`n + 3 <= 5` and `true` differ"),
        ("n < 2", "n < 3", "`n < 2` and `n < 3` differ"),
        ("n + 1", "n + 3", "`n + 1` and `n + 3` differ"),
        ("n + 1", "2", "`n + 1` and `2` differ"),
        ("n < m", "k < m", "`n` and `k` differ"),
        ("n + 3", "m + 3", "`n` and `m` differ"),
        ("2 + 3", "6", "`5` and `6` differ"),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            def shown(n: Nat, m: Nat, k: Nat, f: (Nat) -> Nat) -> Eq()(${left}, ${right}) =>
                Eq/refl();
            /std/print("ok")
            "#,
            left,
            right
        ));
        assert!(report.contains(&format!("│  {parted}\n")), "{report}");
    }
}

// Two numbers apart by an equation of the ring are equal at every value and compute apart, so a mismatch that parted at them says what proves the two one and what carries a value across, beneath a constructor's index, a product or a call, and at the two sides themselves. Two that no law makes one are told apart by where they part.
#[test]
fn a_report_says_of_two_numbers_a_law_makes_one_that_a_law_does() {
    let report = |left: &str, right: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, Int, Eq}
            def shown(n: Nat, m: Nat, k: Nat, i: Int, f: (Nat) -> Nat) -> Eq()(${left}, ${right}) => Eq/refl();
            /std/print("ok")
            "#,
            left,
            right
        ))
    };
    let by_law = |this: &str, that: &str| {
        format!(
            "│  `{this}` and `{that}` are equal by a law, and compute apart\n│  `/std/prove()` proves them equal, and `Eq/subst` takes a value from one to the other\n"
        )
    };
    for (left, right, this, that) in [
        ("n + m", "m + n", "n + m", "m + n"),
        ("n * (m + 1)", "n * m + n", "n * (m + 1)", "n * m + n"),
        ("i + +1 + +2", "i + +3", "i + +1 + +2", "i + +3"),
        ("f(n + m)", "f(m + n)", "n + m", "m + n"),
    ] {
        let report = report(left, right);
        assert!(report.contains(&by_law(this, that)), "{report}");
    }
    for (left, right, parted) in [
        ("n + m", "n + k", "`m` and `k` differ"),
        ("f(n) + m", "m + f(k)", "`f(n)` and `m` differ"),
    ] {
        let report = report(left, right);
        assert!(
            report.contains(&format!("│  {parted}\n")) && !report.contains("by a law"),
            "{report}"
        );
    }
}

// A type computed from a number by a `match` parts inside a body nobody wrote where it is called, so two of its calls are told of the numbers they were called with, and the way out the report names is one. Calls that part in an argument no law answers for are told of no law, which would not make them one.
#[test]
fn a_type_computed_from_a_number_is_told_of_the_law_its_calls_part_at() {
    let program = |declared: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, List, prove}
            def S(n: Nat, m: Nat) -> Type => match n | 0 => Nat | _ + 1 => match m | 0 => Nat | _ + 1 => List(Nat) end end;
            ${declared}
            /std/print("ok")
            "#,
            declared
        )
    };
    let law = "│  `a + b` and `b + a` are equal by a law, and compute apart\n│  `prove()` proves them equal, and `Eq/subst` takes a value from one to the other\n";

    for (this, that) in [("a + b, a", "b + a, a"), ("a + b, a + b", "b + a, b + a")] {
        let told = error(&program(&format!(
            "def used(a: Nat, b: Nat, x: S({this})) -> S({that}) => x;"
        )));
        assert!(told.contains(law), "{told}");
    }
    let apart = error(&program(
        "def used(a: Nat, b: Nat, x: S(a + b, a)) -> S(b + a, b) => x;",
    ));
    assert!(!apart.contains("by a law"), "{apart}");
    assert_eq!(
        run(&program(
            "def used(a: Nat, b: Nat, x: S(a + b, a)) -> S(b + a, a) => Eq/subst((n) => S(n, a), prove(), x);"
        )),
        b"ok"
    );
}

// The way out the report names is one: a value at `n * m + n` is taken to `n * (m + 1)` along what `prove()` proves.
#[test]
fn a_value_is_taken_from_one_number_to_the_other_as_the_report_says() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            use /std/List/{Sized}
            def carried(n: Nat, m: Nat, v: Sized(Nat, n * m + n)) -> Sized(Nat, n * (m + 1)) => ${body};
            /std/print("ok")
            "#,
            body
        )
    };

    assert_eq!(
        run(&program(
            "Eq/subst((length: Nat) => Sized(Nat, length), prove(), v)"
        )),
        b"ok"
    );
    let refused = error(&program("v"));
    assert!(
        refused.contains("`n * m + n` and `n * (m + 1)` are equal by a law, and compute apart"),
        "{refused}"
    );
}

// An operator is written by its sign where the carrier's own witness answers it and by its function's call where a premise answers it first, though both are one node: what was written outside a `use` binder is not read under it.
#[test]
fn a_report_writes_an_operator_anew_under_a_premise() {
    let report = error(
        r#"
        use /std/{Nat, Eq}
        use /std/ops/{Mul}
        def shown(n: Nat, k: (m: Nat, g: (use Mul(Nat)) -> Nat) -> Nat) -> Nat =>
            let _: Eq()(((t: Nat) => k(t, (use _) => t))(n * n), 2) = Eq/refl();
            0;
        /std/print("ok")
        "#,
    );

    assert!(
        report.contains("k(n * n, (use _) => Nat/mul(n, n))"),
        "{report}"
    );
}

// The report re-enters the arm of a match on a call as it was typed: the case is solved before its scrutinee is recorded there too, so `q.x` is `p.x` in the arm on `f(p, q)`, the bound `same` asks is filled again where the reader stands, and the report leaves it out. The match stands there twice, as it does on a proof with a name.
#[test]
fn a_report_enters_the_arm_of_a_match_on_a_call_as_it_was_typed() {
    let report = error(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}

        struct P: Type { x: Nat, y: Nat }

        def same(n: Nat, m: Nat, @_: Holds(n == m)) -> Nat => n;

        def shown(p: P, q: P, f: (p: P, q: P) -> Eq()(p.x, q.x)) -> Nat =>
            let _: Eq()(match f(p, q) | refl() => same(p.x, q.x) end, 2) = Eq/refl();
            0;

        /std/print("ok")
        "#,
    );

    assert!(
        report.contains("match f(p, q) | refl(@_) => same(p.x, q.x) end, 2)"),
        "{report}"
    );
}

/// A report leaves out a hidden argument where the call as written gives it back, and writes it where it would not: `low(p)` says both its sides, stated by a comparison, and of `less(s)`, whose difference is `7`, both sides are written, since a difference of two numbers says neither.
#[test]
fn a_report_leaves_out_the_hidden_arguments_a_call_gives_back() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
        def low(@a: Nat, @b: Nat, _p: Holds(a <= b)) -> Nat => a + b;
        def less(@a: Nat, @b: Nat, _g: Gap(a - b)) -> Nat => a + b;
        def used(x: Nat, y: Nat, p: Holds(x <= y), g: Gap(x - y), s: Gap(7)) ->
            {Gap(low(p) * less(g) * less(@9, @2, s)), Gap(1)} =>
            (Gap/gap(low(p)), Gap/gap(2));
        /std/print("no")
        "#,
    );

    assert!(
        report.contains("low(p)") && report.contains("less(g)"),
        "{report}"
    );
    assert!(report.contains("less(@9, @2, s)"), "{report}");
}

/// A hidden argument the call's result names is written where the plain ones leave it several answers, since the type a paste stands at may offer another: `kept(@x, g)` answers `Gap(x)`, and `g: Gap(x - y)` alone has one answer for `y` once `x` is written and none that is `x`'s own. One its argument states bare is left out, though the result names it.
#[test]
fn a_report_writes_a_hidden_argument_the_calls_result_names_and_its_parts_leave_open() {
    let report = error(
        r#"
        use /std/{Nat, Eq}
        induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
        def kept(@a: Nat, @b: Nat, _g: Gap(a - b)) -> Gap(a) => Gap/gap(a);
        def same(@a: Nat, g: Gap(a)) -> Gap(a) => g;
        def _used(x: Nat, y: Nat, g: Gap(x - y)) -> Eq()(same(kept(@x, @y, g)), Gap/gap(x)) => 3;
        /std/print("no")
        "#,
    );

    assert!(report.contains("same(kept(@x, g))"), "{report}");
}

/// A witness a report leaves out is a goal of the pasted call, which waits for what the call's other arguments say, so a hidden argument its type names is left out where one of them says it and written where none does: `F` is what `m` says it is in `before(m)`, and `beside` takes a number that says nothing of it. What is left out is found again, `before(m)` checked as it is told and `Eql(?)` answered once `x` says what the type is.
#[test]
fn a_report_writes_a_hidden_argument_a_witness_it_leaves_out_waits_on() {
    let source = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/ops/{Eql, Monad}
            struct Fwd(S: Type, A: Type): pub Type { A }
            satisfy (@S: Type) -> Monad((A: Type) => Fwd(S, A)) {
                pure(a) => Fwd { a },
                bind(m, next) => Fwd { next(m.0).0 },
            }
            induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
            def before(@F: (Type, Type) -> Type, use Monad((A: Type) => F(Bool, A)), _m: F(Bool, Nat)) -> Nat => 1;
            def beside(@F: (Type, Type) -> Type, use Monad((A: Type) => F(Bool, A)), _n: Nat) -> Nat => 1;
            def alike(@A: Type, use Eql(A), a: A) -> Bool => a == a;
            def counted(b: Bool, n: Nat) -> Nat => match b | true => n | false => 0 end;
            def _used(x: Nat, m: Fwd(Bool, Nat)${body};
            /std/print("no")
            "#,
            body,
        )
    };
    let held = |call: &str| {
        fill!(
            ", g: Gap(counted(alike(@Nat, x), ${call}))) -> Gap(2) => g",
            call
        )
    };
    let fwd = "@(S: Type, A: Type) => Fwd(S, A)";

    for (call, told) in [
        (format!("before({fwd}, m)"), "before(m)"),
        (format!("beside({fwd}, x)"), "beside(@Fwd, x)"),
    ] {
        let report = error(&source(&held(&call)));
        assert!(
            report.contains(&format!("counted(alike(x), {told})")),
            "{report}"
        );
        assert_eq!(
            typecheck(&source(&format!(") -> Nat => counted(alike(x), {told})"))),
            Ok(()),
            "{told}"
        );
    }
    let refusal = typecheck(&source(") -> Nat => beside(x)")).unwrap_err();
    assert!(refusal.contains("uninferred argument"), "{refusal}");
}

// A refused `Eq/refl()` names the call that proves the claim where the compiler finds a proof from the facts in scope: an arm's name for a part of a value, two arms' names for one, a parameter, and what a matched value says of its indices. A claim that does not hold is told of nothing, and so is a proof that is no `Eq/refl()`.
#[test]
fn a_refused_proof_by_computing_names_the_proof_the_compiler_finds() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Option, Eq}
            use /std/Bool/{Holds}
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def again(n: Nat) -> Option(Nat) => Option/some(n);
            induct Pair: (Nat, Nat) -> pub Type | pair(k: Nat): (k, k) end
            def f(g: (Nat) -> Nat, n: Nat, m: Nat, low: Holds(n <= 0), same: Eq()(m, m), next: (k: Nat) -> Pair(g(k), g(k + 1))) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };

    for (body, proved) in [
        (
            "match wrap(g(n)) | none() => 0 | some(w) => let _: Eq()(w, g(n)) = Eq/refl(); 1 end",
            true,
        ),
        (
            "match wrap(g(n)) | none() => 0 | some(w) => match again(g(n)) | none() => 0 | some(u) => let _: Eq()(w, u) = Eq/refl(); 1 end end",
            true,
        ),
        ("let _: Eq()(n, 0) = Eq/refl(); 1", true),
        (
            "match next(m) | pair(_) => let _: Eq()(g(m), g(m + 1)) = Eq/refl(); 1 end",
            true,
        ),
        (
            "match next(m) | pair(_) => let _: Eq()(g(m), g(m + 2)) = Eq/refl(); 1 end",
            false,
        ),
        (
            "match wrap(g(n)) | none() => 0 | some(w) => let _: Eq()(w, g(n) + 1) = Eq/refl(); 1 end",
            false,
        ),
        (
            "match wrap(g(n)) | none() => 0 | some(w) => let _: Eq()(w, g(n)) = same; 1 end",
            false,
        ),
    ] {
        let report = error(&program(body));
        assert!(report.contains("type mismatch\n"), "{report}");
        assert_eq!(
            report.contains("\n│  `/std/prove()` proves it, from the facts in scope\n"),
            proved,
            "{report}"
        );
        assert_eq!(report.contains("prove()"), proved, "{report}");
    }
}

/// The report of a refused `Eq/refl()` asks whether `prove()` proves the claim, and the prover tries `Eq/refl()` first: that one stands nowhere in the text, so nothing is asked of it again, and the report comes to an end.
#[test]
fn a_refused_proof_by_computing_is_reported_once() {
    let program = |other: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Sep: (A: Type, b: A) -> Type | sep(): (Nat, 0) end
            def f(g: (Nat) -> Type, x: g(0), y: g(0), e: Sep(g(0), x)) -> Eq()(x, ${other}) => match e | sep() => Eq/refl() end;
            /std/print("")
            "#,
            other
        )
    };

    assert_eq!(typecheck(&program("x")), Ok(()));
    let report = error(&program("y"));
    assert!(
        report.starts_with("type mismatch") && !report.contains("prove()"),
        "{report}"
    );
}
