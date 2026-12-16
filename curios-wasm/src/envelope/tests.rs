//! Each limit, under an envelope of one small figure: a module at it is encoded, and one past it is refused by what it counts, how many and the most an engine takes.

use {
    super::*,
    crate::{writer::to_bytes_within, *},
};

/// The module of `count` things `text` writes, encoded under `envelope`.
fn encoded(envelope: Envelope, text: &dyn Fn(usize) -> String, count: usize) -> Result<(), String> {
    let text = text(count);
    let module = text
        .parse::<Module>()
        .unwrap_or_else(|error| panic!("expected a module, not {error:?}: {text}"));

    to_bytes_within(&module, Names::Omitted, envelope)
        .map(drop)
        .map_err(|exceeded| exceeded.to_string())
}

/// `item` written for each index below `count`.
fn each(count: usize, item: impl Fn(usize) -> String) -> String {
    (0..count).map(item).collect::<Vec<_>>().join(" ")
}

const ANY: Envelope = Envelope::ENGINES;
const UNIT: &str = "(type $unit (func))";

/// A module holding `count` of what one row counts.
type Text = &'static dyn Fn(usize) -> String;

/// Every row of the envelope: the figure it is tried under, three of it, the module of so many, and what one of four is refused as.
const ROWS: &[(Envelope, Text, &str)] = &[
    (
        Envelope { fields: 3, ..ANY },
        &|n| {
            format!(
                "(module $m (type $wide (struct {})))",
                each(n, |i| format!("(field $f{i} i32)"))
            )
        },
        "the type `wide` has 4 fields",
    ),
    (
        Envelope { params: 3, ..ANY },
        &|n| {
            format!(
                "(module $m (type $taking (func (param {}))))",
                each(n, |_| "i32".into())
            )
        },
        "the type `taking` has 4 parameters",
    ),
    (
        Envelope { results: 3, ..ANY },
        &|n| {
            format!(
                "(module $m (type $giving (func (result {}))))",
                each(n, |_| "i32".into())
            )
        },
        "the type `giving` has 4 results",
    ),
    (
        Envelope {
            supertypes: 3,
            ..ANY
        },
        &|n| {
            let below = each(n, |i| format!("(type $t{} (sub $t{i} (struct)))", i + 1));
            format!("(module $m (type $t0 (sub (struct))) {below})")
        },
        "the type `t4` has 4 supertypes one above another",
    ),
    (
        Envelope { locals: 3, ..ANY },
        &|n| {
            let locals = each(n - 1, |i| format!("(local $l{i} i32)"));
            format!(
                "(module $m (type $one (func (param i32))) (func $f (type $one) (param $p i32) {locals}))"
            )
        },
        "the function `f` has 4 locals",
    ),
    (
        Envelope { code: 5, ..ANY },
        // The count of its locals and its `end` are a byte each.
        &|n| {
            format!(
                "(module $m {UNIT} (func $f (type $unit) {}))",
                each(n, |_| "unreachable".into())
            )
        },
        "the function `f` has 6 bytes of code",
    ),
    (
        Envelope {
            fixed_elements: 3,
            ..ANY
        },
        &|n| {
            let elements = each(n, |_| "i32.const 0".into());
            format!(
                "(module $m {UNIT} (type $a (array i32)) (func $f (type $unit) block $b {elements} array.new_fixed $a {n} drop end))"
            )
        },
        "a fixed array in the function `f` has 4 elements",
    ),
    (
        Envelope { branches: 3, ..ANY },
        &|n| {
            let labels = each(n, |_| "$b".into());
            format!(
                "(module $m {UNIT} (func $f (type $unit) block $b i32.const 0 br_table {labels} $b end))"
            )
        },
        "a jump table in the function `f` has 4 entries",
    ),
    (
        Envelope { tables: 3, ..ANY },
        &|n| {
            let tables = each(n - 1, |i| format!("(table $t{i} i32 1 (ref null func))"));
            format!(
                r#"(module $m (import "env" "t" (table $given i32 1 (ref null func))) {tables})"#
            )
        },
        "the module has 4 tables",
    ),
    (
        Envelope { memories: 3, ..ANY },
        &|n| {
            let memories = each(n - 1, |i| format!("(memory $m{i} i32 1)"));
            format!(r#"(module $m (import "env" "m" (memory $given i32 1)) {memories})"#)
        },
        "the module has 4 memories",
    ),
    (
        Envelope { datas: 3, ..ANY },
        &|n| {
            format!(
                "(module $m {})",
                each(n, |i| format!(r#"(data $d{i} "\00")"#))
            )
        },
        "the module has 4 data segments",
    ),
    (
        Envelope { elems: 3, ..ANY },
        &|n| {
            let elems = each(n, |i| format!("(elem $e{i} func $f)"));
            format!("(module $m {UNIT} (func $f (type $unit)) {elems})")
        },
        "the module has 4 element segments",
    ),
    (
        Envelope { slots: 3, ..ANY },
        &|n| format!("(module $m (table $t i32 {n} (ref null func)))"),
        "the table `t` has 4 slots",
    ),
    (
        Envelope { slots: 3, ..ANY },
        &|n| {
            format!(
                "(module $m {UNIT} (func $f (type $unit)) (elem $e func {}))",
                each(n, |_| "$f".into())
            )
        },
        "the element segment `e` has 4 entries",
    ),
    (
        Envelope { name: 3, ..ANY },
        &|n| {
            format!(
                r#"(module $m {UNIT} (import "env" "{}" (func $f (type $unit))))"#,
                "n".repeat(n)
            )
        },
        "an import's name has 4 bytes",
    ),
    (
        Envelope { name: 3, ..ANY },
        &|n| {
            format!(
                r#"(module $m {UNIT} (func $f (type $unit)) (export "{}" (func $f)))"#,
                "n".repeat(n)
            )
        },
        "an export's name has 4 bytes",
    ),
    (
        Envelope { items: 3, ..ANY },
        &|n| {
            format!(
                "(module $m {})",
                each(n, |i| format!("(type $t{i} (func))"))
            )
        },
        "the module has 4 types",
    ),
    (
        Envelope { items: 3, ..ANY },
        &|n| {
            let funcs = each(n - 1, |i| format!("(func $f{i} (type $unit))"));
            format!(r#"(module $m {UNIT} (import "env" "f" (func $given (type $unit))) {funcs})"#)
        },
        "the module has 4 functions",
    ),
    (
        Envelope { items: 3, ..ANY },
        &|n| {
            format!(
                "(module $m {})",
                each(n, |i| format!("(global $g{i} i32 i32.const 0)"))
            )
        },
        "the module has 4 globals",
    ),
    (
        Envelope { items: 3, ..ANY },
        &|n| {
            let imports = each(n, |i| {
                format!(r#"(import "env" "m{i}" (memory $m{i} i32 1))"#)
            });
            format!("(module $m {imports})")
        },
        "the module has 4 imports",
    ),
    (
        Envelope { items: 3, ..ANY },
        &|n| {
            let exports = each(n, |i| format!(r#"(export "{i}" (func $f))"#));
            format!("(module $m {UNIT} (func $f (type $unit)) {exports})")
        },
        "the module has 4 exports",
    ),
    (
        // Its magic and its version, four bytes each, and then a section of one type.
        Envelope { module: 8, ..ANY },
        &|n| {
            if n > 3 {
                "(module $m (type $t (func)))".into()
            } else {
                "(module $m)".into()
            }
        },
        "the module has 14 bytes",
    ),
];

#[test]
fn a_module_at_a_limit_is_encoded_and_one_past_it_is_refused_by_name() {
    for (envelope, text, said) in ROWS {
        assert_eq!(encoded(*envelope, text, 3), Ok(()), "{said}");

        let refused = encoded(*envelope, text, 4).expect_err(said);
        assert!(
            refused.starts_with(&format!("{said}, where an engine takes at most ")),
            "{refused}"
        );
    }
}

/// No program is refused for its size, so the refusal is the compiler's own fault, and says which limit.
#[test]
fn a_limit_passed_is_reported_as_a_fault_of_the_compilers() {
    let module = "(module $m (type $t (func (param i32 i32))))"
        .parse::<Module>()
        .expect("expected a module");
    let exceeded = to_bytes_within(&module, Names::Omitted, Envelope { params: 1, ..ANY })
        .expect_err("a type of two parameters is past one");

    assert_eq!(
        exceeded.report().message(),
        "compiler fault\n  the emitted module passes a limit of the engines that run it\n  the type `t` has 2 parameters, where an engine takes at most 1"
    );
}
