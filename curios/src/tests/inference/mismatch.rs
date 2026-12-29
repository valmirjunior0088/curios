//! What a mismatch says beyond its two types: the one function that makes a value of the type due out of the value given, and the value one of the types rests on, which a refusal of the type for a witness or a shape says as well.

use {crate::test_support::*, curios_common::fill};

/// The program whose `handed` gives `given`, an expression over `held`, where a value of `due` is wanted.
fn handed(held: &str, given: &str, due: &str) -> String {
    fill!(
        r#"
        def handed(held: ${held}) -> ${due} => ${given};
        /std/print("ok")
        "#,
        held,
        given,
        due,
    )
}

/// The program that declares `declared`, over the names the tests of its own functions write.
fn declaring(declared: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Str}
        use /std/Bool/{Holds}
        ${declared}
        /std/print("ok")
        "#,
        declared,
    )
}

/// The function is had from the module of either type, and where none answers the type due the one that answers a type holding it is named, with that type. So is it beside one that takes every value to the type due, which answers something else for a value that has none: `of_bytes_lossy`, `Json/Number/exponent` and `Weekday/of_days_from_monday`; a constructor, which keeps the value whole, is named all the same, `Json/str` beside `Json/decode`. A function its module takes from a file of its own is one of the module's, as `Set/to_list` and `Json/encode` are. What is named compiles in the place of the value.
///
/// A numeral is the number it spells: one that `of` takes is told of `of`, and one past its limit of what decides it.
#[test]
fn a_mismatch_names_the_one_function_that_makes_the_type_due() {
    for (held, given, due, function, answer) in [
        (
            "/std/Nat",
            "held",
            "/std/Str",
            "/std/Nat/to_str",
            "/std/Str",
        ),
        (
            "/std/Str",
            "held",
            "/std/Nat",
            "/std/Nat/try_of_str",
            "/std/Option(/std/Nat)",
        ),
        (
            "/std/Nat",
            "held",
            "/std/Int",
            "/std/Int/of_nat",
            "/std/Int",
        ),
        (
            "/std/Bytes",
            "held",
            "/std/Str",
            "/std/Str/try_of_bytes",
            "/std/Result(/std/Nat, /std/Str)",
        ),
        (
            "/std/Json/Number",
            "held",
            "/std/Int",
            "/std/Json/Number/try_to_int",
            "/std/Option(/std/Int)",
        ),
        (
            "/std/Nat",
            "held",
            "/std/time/Weekday",
            "/std/time/Weekday/try_of_nat",
            "/std/Option(/std/time/Weekday)",
        ),
        (
            "/std/Nat",
            "80",
            "/std/tcp/Port",
            "/std/tcp/Port/of",
            "/std/tcp/Port",
        ),
        (
            "/std/Nat",
            "80800",
            "/std/tcp/Port",
            "/std/tcp/Port/try_of",
            "/std/Option(/std/tcp/Port)",
        ),
        (
            "/std/Nat",
            "9600",
            "/std/Serial/Baud",
            "/std/Serial/Baud/of",
            "/std/Serial/Baud",
        ),
        (
            "/std/Nat",
            "404",
            "/std/http/Status",
            "/std/http/Status/of",
            "/std/http/Status",
        ),
        (
            "/std/List(/std/Nat)",
            "held",
            "/std/Set(/std/Nat)",
            "/std/Set/of_list",
            "/std/Set(/std/Nat)",
        ),
        (
            "/std/Str",
            r#""notes.txt""#,
            "/std/Path",
            "/std/Path/of_str",
            "/std/Path",
        ),
        (
            "/std/Str",
            "held",
            "/std/List(/std/Char)",
            "/std/Str/to_list",
            "/std/List(/std/Char)",
        ),
        (
            "/std/Str",
            "held",
            "/std/http/Url",
            "/std/http/Url/try_of_str",
            "/std/Result(/std/Parse/Error, /std/http/Url)",
        ),
        (
            "/std/Path",
            "held",
            "/std/Str",
            "/std/Path/try_to_str",
            "/std/Result(/std/Nat, /std/Str)",
        ),
        (
            "/std/Set(/std/Nat)",
            "held",
            "/std/List(/std/Nat)",
            "/std/Set/to_list",
            "/std/List(/std/Nat)",
        ),
        (
            "/std/Json",
            "held",
            "/std/Str",
            "/std/Json/encode",
            "/std/Str",
        ),
        (
            "/std/Str",
            "held",
            "/std/Json",
            "/std/Json/str",
            "/std/Json",
        ),
        (
            "/std/Str",
            r#""https://a.example/next""#,
            "/std/http/Url",
            "/std/http/Url/of_str",
            "/std/http/Url",
        ),
    ] {
        let report = error(&handed(held, given, due));
        assert!(
            report.contains(&format!("│  `{function}` makes it a `{answer}`\n")),
            "{report}"
        );
        assert_eq!(
            run(&handed(held, &format!("{function}({given})"), answer)),
            b"ok"
        );
    }
}

/// What a value is told by is read where it stands written and never computed: a text under a name, or a number a guard bounds, meets the claim of the function that asks one, and a call, though it comes to such a text, is told of the function that takes every one.
#[test]
fn a_mismatch_computes_no_value_it_is_about() {
    for (value, due, function) in [
        ("address", "Url", "Url/of_str"),
        (
            "match 100 <= held && held <= 999 | true => held | false => Status/of(404) end",
            "Status",
            "Status/of",
        ),
        ("text", "Url", "Url/try_of_str"),
        (r#"Str/concat("http://", "h/")"#, "Url", "Url/try_of_str"),
        (
            r#"let text = Str/concat("http://", "h/"); text"#,
            "Url",
            "Url/try_of_str",
        ),
    ] {
        let report = error(&fill!(
            r#"
        use /std/{Nat, Str}
        use /std/http/{Status, Url}
        def address: Str = "http://h/";
        def handed(held: Nat, text: Str) -> ${due} => ${value};
        /std/print("ok")
        "#,
            due,
            value
        ));
        assert!(
            report.contains(&format!("│  `{function}` makes it a")),
            "{value}: {report}"
        );
    }
}

/// A numeral that the one function refuses is told of nothing where no other decides it: no status is `1000`, and none answers whether a number is one.
#[test]
fn a_numeral_the_one_function_refuses_is_told_of_nothing() {
    let report = error(&handed("/std/Nat", "1000", "/std/http/Status"));
    assert!(report.contains("type mismatch"), "{report}");
    assert!(!report.contains("makes it a"), "{report}");
}

/// A function whose claim about the value takes more than a report may spend is not known to take it or to refuse it, so nothing is named; one whose claim is soon computed is.
#[test]
fn a_mismatch_whose_search_ran_out_names_nothing() {
    for (steps, named) in [("3", true), ("100000000", false)] {
        let report = error(&declaring(&fill!(
            r#"struct Percent: Type { part: Nat }
        def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
        def of(part: Nat, @most: Holds(slow(${steps}) <= part)) -> Percent => Percent { part };
        def done: Percent = 80;"#,
            steps
        )));
        assert!(report.contains("type mismatch"), "{report}");
        assert_eq!(report.contains("`of` makes it a"), named, "{report}");
    }
}

/// Nothing is named where the reader has several to choose among, none for a question the module of the type held answers of its values, which no function there takes back, none that makes a value of any type at all, as `Parse/fail` does of a text, and none whose bound the value leaves open, as `Status/of` does of a number nothing is known of.
#[test]
fn a_mismatch_names_no_function_where_several_do_or_none_goes_back() {
    for (held, due) in [
        ("/std/Nat", "/std/Bool"),
        ("/std/Nat", "/std/Byte"),
        ("/std/Int", "/std/time/Duration"),
        ("/std/Set(/std/Nat)", "/std/Nat"),
        ("/std/Str", "/std/Parse(/std/Str, /std/Nat)"),
        ("/std/Nat", "/std/http/Status"),
    ] {
        let report = error(&handed(held, "held", due));
        assert!(report.contains("type mismatch"), "{report}");
        assert!(!report.contains("makes it a"), "{report}");
    }
}

/// A function of the program's own is named as one of the library's is, where its module holds a type of the mismatch: above the refused declaration or below it, by the path its reader writes, and one that asks a claim of the value where the value meets it. A type's module that states what may be asked of its values names one where another goes back.
#[test]
fn a_mismatch_names_a_function_of_the_programs_own() {
    let celsius = "struct Celsius: Type { degrees: Nat }";
    let of_nat = "def of_nat(degrees: Nat) -> Celsius => Celsius { degrees };";
    let outside = "def outside: Celsius = 21;";
    let percent = "struct Percent: Type { part: Nat }
        def of(part: Nat, @most: Holds(part <= 100)) -> Percent => Percent { part };
        def done: Percent = 80;";
    let reading = "mod Reading {
            use /std/{Nat}
            pub struct Reading: Type { degrees: Nat }
            pub def of_nat(degrees: Nat) -> Reading => Reading { degrees };
        }
        def outside: Reading/Reading = 21;";
    let to_nat = "def to_nat(held: Celsius) -> Nat => held.degrees;
        def shown(held: Celsius) -> Nat => held;";

    for (declared, told) in [
        (
            format!("{celsius} {of_nat} {outside}"),
            "`of_nat` makes it a `Celsius`",
        ),
        (
            format!("{outside} {of_nat} {celsius}"),
            "`of_nat` makes it a `Celsius`",
        ),
        (percent.to_string(), "`of` makes it a `Percent`"),
        (
            reading.to_string(),
            "`Reading/of_nat` makes it a `Reading/Reading`",
        ),
        (
            format!("{celsius} {of_nat} {to_nat}"),
            "`to_nat` makes it a `Nat`",
        ),
    ] {
        let report = error(&declaring(&declared));
        assert!(report.contains(&format!("│  {told}\n")), "{report}");
    }
}

/// Nothing of the program's own is named where two do, where the one is refused itself, private to a module its reader stands outside of or asks a claim the value does not meet, nor where it stands in the module of neither type, which leaves the library's its own.
#[test]
fn a_mismatch_names_no_function_of_the_programs_own_that_is_no_one_way() {
    let celsius = "struct Celsius: Type { degrees: Nat }";
    let outside = "def outside: Celsius = 21;";

    for declared in [
        format!(
            "{celsius} {outside}
            def of_nat(degrees: Nat) -> Celsius => Celsius {{ degrees }};
            def of_tenths(tenths: Nat) -> Celsius => Celsius {{ degrees = tenths / 10 }};"
        ),
        format!("{celsius} {outside} def of_nat(degrees: Nat) -> Celsius => degrees;"),
        "mod Reading {
            use /std/{Nat}
            pub struct Reading: Type { degrees: Nat }
            def of_nat(degrees: Nat) -> Reading => Reading { degrees };
        }
        def outside: Reading/Reading = 21;"
            .to_string(),
        "struct Percent: Type { part: Nat }
        def of(part: Nat, @most: Holds(part <= 100)) -> Percent => Percent { part };
        def done: Percent = 800;"
            .to_string(),
    ] {
        let report = error(&declaring(&declared));
        assert!(report.contains("type mismatch"), "{report}");
        assert!(!report.contains("makes it a"), "{report}");
    }

    let report = error(&declaring(
        r#"def shout(n: Nat) -> Str => Str/concat(Nat/to_str(n), "!");
        def label: Str = 21;"#,
    ));
    assert!(
        report.contains("│  `Nat/to_str` makes it a `Str`\n"),
        "{report}"
    );
}

/// A type written of a parameter is no value, so where its call expects another nothing is said of how a value of the one gives the other: no function is named, no `match` takes one out, and no action is lifted.
#[test]
fn a_type_written_of_a_parameter_is_told_of_no_way_across() {
    let mapped = |due: &str, function: &str| {
        fill!(
            r#"
        use /std/{Nat, Str, List}
        def mapped(list: List(${due})) -> List(Nat) => List/map(list, ${function});
        /std/print("ok")
        "#,
            due,
            function,
        )
    };

    for (due, function, written) in [
        ("Str", "(x: Nat) => x + 1", "Nat"),
        ("Nat", "(x: /std/Option(Nat)) => 0", "/std/Option(Nat)"),
        ("/std/Option(Nat)", "(x: /std/Io(Nat)) => 0", "/std/Io(Nat)"),
    ] {
        let report = error(&mapped(due, function));
        assert!(
            report.contains(&format!(
                "type mismatch\n│  inferred: `{written}`\n│  expected: `{due}`\n"
            )),
            "{report}"
        );
        for told in ["makes it a", "take it out", "embed"] {
            assert!(!report.contains(told), "{told}: {report}");
        }
    }

    assert_eq!(run(&mapped("Str", "(x: Str) => Str/length(x)")), b"ok");
}

/// A function of the program's own whose claim about the value takes more than a report may spend is not named, and the report says that it ran out. The control decides the claim within it.
#[test]
fn a_mismatch_whose_search_of_the_programs_own_ran_out_says_so() {
    let ran_out = "this report ran out of its budget, and may leave something out";
    let report = |rounds: &str| {
        error(&declaring(&format!(
            "struct Percent: Type {{ part: Nat }}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def of(part: Nat, @most: Holds(slow({rounds}) <= part)) -> Percent => Percent {{ part }};
            def done: Percent = 80;"
        )))
    };

    let decided = report("3");
    assert!(
        decided.contains("`of` makes it a `Percent`") && !decided.contains(ran_out),
        "{decided}"
    );

    let undecided = report("100000000");
    assert!(
        undecided.contains("type mismatch")
            && undecided.contains(ran_out)
            && !undecided.contains("makes it a"),
        "{undecided}"
    );
}

/// The report `documentation/usage.md` shows, the function spelled by the import it is reached through.
#[test]
fn a_function_is_named_by_the_import_its_reader_wrote() {
    let report = error(
        r#"use /std/{Nat, Str}
def double(n: Nat) -> Nat => n * 2;
def label: Str = double(21);
/std/print(label)
"#,
    );

    assert!(
        report.contains(
            "type mismatch\n│  inferred: `Nat`\n│  expected: `Str`\n│  `Nat/to_str` makes it a `Str`\n│\n│  3 │ def label: Str = double(21);\n"
        ),
        "{report}"
    );
}

/// The program whose `tried` takes `scope` and answers `answer` by `body`, among types a `match` gives.
fn tried(scope: &str, answer: &str, body: &str) -> String {
    fill!(
        r#"
        use /std/{Bool, Nat, Str, Char, Show}
        use /std/Bool/{True, False}
        induct Way: pub Type | number() | text() end
        struct State: Type { way: Way }
        def Held(way: Way) -> Type => match way | number() => Nat | text() => Str end;
        def Picked(flag: Bool) -> Type =>
            Held(match flag | true => Way/number() | false => Way/text() end);
        def way_of(n: Nat) -> Way => match n | 0 => Way/number() | _ => Way/text() end;
        def Fine(way: Way) -> Prop => match way | number() => True | text() => False end;
        def Many(n: Nat) -> Type => match n | 0 => Nat | k + 1 => Many(k) end;
        def Never(no: False) -> Type => match no end;
        def Named(s: Str) -> Type => match s | "a" => Nat | _ => Str end;
        def Lettered(c: Char) -> Type => match c | 'a' => Nat | _ => Str end;
        mod Door {
            use /std/{Bool, Nat, Str}
            pub induct Door: Type | open() | shut() end
            pub def Held(door: Door) -> Type => match door | open() => Nat | shut() => Str end;
            def Told(passes: Bool) -> Type => match passes | true => Nat | false => Str end;
            pub def Passed(door: Door) -> Type =>
                Told(match door | open() => true | shut() => false end);
        }
        def tried(${scope}) -> ${answer} => ${body};
        /std/print("ok")
        "#,
        scope,
        answer,
        body,
    )
}

/// A type that is one type or another by what a value is says which value, whatever it was refused for: a witness, a shape, or another type on either side. The value is a variable, a field read or a call, and where a `match` makes it, what that takes apart.
#[test]
fn a_type_that_rests_on_a_value_names_it() {
    for (scope, answer, body, type_, value) in [
        (
            "way: Way, held: Held(way)",
            "Str",
            "Show/show(held)",
            "Held(way)",
            "way",
        ),
        (
            "way: Way, held: Held(way)",
            "Nat",
            "held",
            "Held(way)",
            "way",
        ),
        ("way: Way, n: Nat", "Held(way)", "n", "Held(way)", "way"),
        (
            "way: Way, held: Held(way)",
            "Nat",
            "held.0",
            "Held(way)",
            "way",
        ),
        (
            "way: Way, held: Held(way)",
            "Nat",
            "held(1)",
            "Held(way)",
            "way",
        ),
        ("way: Way", "Held(way)", "(x) => x", "Held(way)", "way"),
        ("way: Way", "Held(way)", "(1, 2)", "Held(way)", "way"),
        (
            "state: State, held: Held(state.way)",
            "Nat",
            "held",
            "Held(state.way)",
            "state.way",
        ),
        (
            "n: Nat, held: Held(way_of(n))",
            "Nat",
            "held",
            "Held(way_of(n))",
            "way_of(n)",
        ),
        (
            "flag: Bool, held: Picked(flag)",
            "Nat",
            "held",
            "Picked(flag)",
            "flag",
        ),
        ("s: Str, held: Named(s)", "Nat", "held", "Named(s)", "s"),
        (
            "c: Char, held: Lettered(c)",
            "Nat",
            "held",
            "Lettered(c)",
            "c",
        ),
    ] {
        let report = error(&tried(scope, answer, body));
        assert!(
            report.contains(&format!(
                "│  `{type_}` depends on `{value}`, so `match` on `{value}` and name its case\n"
            )),
            "{report}"
        );
    }
}

/// What the report says is so: an arm on the value it names, be it a variable, a field read or a call, has the type of its case.
#[test]
fn an_arm_on_the_value_a_type_rests_on_has_the_type_of_its_case() {
    for (scope, value) in [
        ("way: Way, held: Held(way)", "way"),
        ("state: State, held: Held(state.way)", "state.way"),
        ("n: Nat, held: Held(way_of(n))", "way_of(n)"),
    ] {
        let taken = format!("match {value} | number() => held | text() => 0 end");
        assert_eq!(run(&tried(scope, "Nat", &taken)), b"ok");
    }
    for (scope, taken) in [
        (
            "flag: Bool, held: Picked(flag)",
            "match flag | true => held | false => 0 end",
        ),
        (
            "s: Str, held: Named(s)",
            r#"match s | "a" => held | _ => 0 end"#,
        ),
        (
            "c: Char, held: Lettered(c)",
            "match c | 'a' => held | _ => 0 end",
        ),
    ] {
        assert_eq!(run(&tried(scope, "Nat", taken)), b"ok");
    }
}

/// Nothing is said to rest on a value where naming its case would not say what the type is, or would be no way on: two types that each rest on one, a type a variable heads, a call of a recursion, a proposition, a value with no case, and one whose cases are private to another module, taken apart by the type itself or by a `match` within it.
#[test]
fn a_type_no_one_case_settles_names_no_value() {
    for (scope, answer, body) in [
        ("a: Way, b: Way, held: Held(a)", "Held(b)", "held"),
        ("A: Type, held: A", "Nat", "held"),
        ("n: Nat, held: Many(n)", "Str", "held"),
        ("way: Way", "Fine(way)", "True/qed()"),
        ("no: False, held: Never(no)", "Nat", "held"),
        ("door: Door/Door, held: Door/Held(door)", "Nat", "held"),
        ("door: Door/Door, held: Door/Passed(door)", "Nat", "held"),
    ] {
        let report = error(&tried(scope, answer, body));
        assert!(report.contains("type mismatch"), "{report}");
        assert!(!report.contains("so `match` on"), "{report}");
    }
}
