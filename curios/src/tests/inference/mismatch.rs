//! What a mismatch says beyond its two types: the one function that makes a value of the type due out of the value given.

use {crate::test_support::*, curios_common::fill};

/// The program whose `handed` gives `given`, an expression over `held`, where a value of `due` is wanted.
fn handed(held: &str, given: &str, due: &str) -> String {
    fill!(
        r#"
        let handed(held: ${held}) -> ${due} => ${given};
        /std/print("ok")
        "#,
        held,
        given,
        due,
    )
}

/// The function is had from the module of either type, and where none answers the type due the one that answers a type holding it is named, with that type. So is it beside one that takes every value to the type due, which answers something else for a value that has none: `of_bytes_lossy`, `Json/Number/exponent` and `Weekday/of_days_from_monday`. What is named compiles in the place of the value.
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
            "/std/Nat",
            "held",
            "/std/tcp/Port",
            "/std/tcp/Port/try_of_nat",
            "/std/Option(/std/tcp/Port)",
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

/// What a value is told by is read where it stands written and never computed: a number under a name, or a local a guard bounds, meets the bound of the function that asks one, and a call, though it comes to such a number, is told of the function that takes every one.
#[test]
fn a_mismatch_computes_no_value_it_is_about() {
    for (value, function) in [
        ("port", "of_nat"),
        (
            "match held < 65536 | true => held | false => Port/of_nat(0) end",
            "of_nat",
        ),
        ("held", "try_of_nat"),
        ("climb(3)", "try_of_nat"),
        ("let held = climb(3); held", "try_of_nat"),
    ] {
        let report = error(&fill!(
            r#"
        use /std/{Nat}
        use /std/tcp/{Port}
        let climb(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => climb(k) + 1 end;
        let port: Nat = 80;
        let handed(held: Nat) -> Port => ${value};
        /std/print("ok")
        "#,
            value
        ));
        assert!(
            report.contains(&format!("│  `Port/{function}` makes it a")),
            "{value}: {report}"
        );
    }
}

/// A function whose claim about the value takes more than a report may spend is not known to take it or to refuse it, so nothing is named, and the one that would answer a `Result` of a text that is plainly a URL least of all.
#[test]
fn a_mismatch_whose_search_ran_out_names_nothing() {
    let report = error(&handed(
        "/std/Str",
        r#""https://a.example/next""#,
        "/std/http/Url",
    ));
    assert!(report.contains("type mismatch"), "{report}");
    assert!(!report.contains("makes it a"), "{report}");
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

/// A type written of a parameter is no value, so where its call expects another nothing is said of how a value of the one gives the other: no function is named, no `match` takes one out, and no action is lifted.
#[test]
fn a_type_written_of_a_parameter_is_told_of_no_way_across() {
    let mapped = |due: &str, function: &str| {
        fill!(
            r#"
        use /std/{Nat, Str, List}
        let mapped(list: List(${due})) -> List(Nat) => List/map(list, ${function});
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

/// The report `documentation/usage.md` shows, the function spelled by the import it is reached through.
#[test]
fn a_function_is_named_by_the_import_its_reader_wrote() {
    let report = error(
        r#"use /std/{Nat, Str}
let double(n: Nat) -> Nat => n * 2;
let label: Str = double(21);
/std/print(label)
"#,
    );

    assert!(
        report.contains(
            "type mismatch\n│  inferred: `Nat`\n│  expected: `Str`\n│  `Nat/to_str` makes it a `Str`\n│\n│  3 │ let label: Str = double(21);\n"
        ),
        "{report}"
    );
}
