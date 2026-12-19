//! What reading past broken items costs as a text of them grows.

use {
    crate::{Measure, phase, read},
    curios_common::Source,
    curios_surface::{Module, PARSE},
};

/// A text of so many pieces of one kind.
type Shape = fn(usize) -> String;

const SHAPES: [(&str, Shape); 16] = [
    ("whole", |size| {
        pieces(size, |n| format!("pub let a{n}: /std/Nat = 1;\n"))
    }),
    ("bracket_left_open", |size| {
        pieces(size, |n| format!("pub let a{n}: /std/Nat = (1;\n"))
    }),
    ("body_left_out", |size| {
        pieces(size, |n| format!("let a{n}: /std/Nat =\n"))
    }),
    ("locals_at_the_margin", |size| {
        let locals = pieces(size, |n| format!("let a{n} = {n};\n"));

        format!("pub let x: /std/Nat =\n{locals}a0 + ;\n")
    }),
    ("documentation_skipped", |size| {
        let lines = pieces(size, |n| format!("--- Line {n}.\n"));

        format!("induct C: pub Type\n| red(x: )\n{lines}| blue()\nend\n")
    }),
    ("modules_closed", |size| {
        pieces(size, |n| {
            format!("mod m{n} {{\n    pub let x: /std/Nat = 1;\n}}\n\n")
        })
    }),
    ("modules_closed_unformatted", |size| {
        pieces(size, |n| {
            format!("mod m{n} {{\n    pub let x: /std/Nat = 1;\npub let y: /std/Nat = 2;\n}}\n\n")
        })
    }),
    ("modules_whose_item_takes_the_brace", |size| {
        pieces(size, |n| {
            format!("mod m{n} {{\n    pub let x: {{ a: /std/Nat\n}}\n\n")
        })
    }),
    ("modules_left_open", |size| {
        pieces(size, |n| {
            format!("mod m{n} {{\n    pub let x: /std/Nat = 1;\n\n")
        })
    }),
    ("modules_left_open_and_empty", |size| {
        pieces(size, |n| format!("mod m{n} {{\n"))
    }),
    ("modules_left_open_between_blocks", |size| {
        pieces(size, |n| {
            format!(
                "mod m{n} {{\n    pub let x: /std/Nat = 1;\n\npub struct S{n}: pub Type {{\n    a: /std/Nat,\n}}\n\n"
            )
        })
    }),
    ("modules_nested_around_a_broken_item", |size| {
        let (opened, closed) = ("mod m {\n".repeat(size), "}\n".repeat(size));

        format!("{opened}pub let x: /std/Nat = ;\n{closed}")
    }),
    ("modules_nested_each_before_a_malformed_comment", |size| {
        "mod m {\n".repeat(size) + &"}\n--x\n".repeat(size)
    }),
    ("one_module_its_items_at_the_margin", |size| {
        one_module(&pieces(size, |n| format!("pub let a{n}: /std/Nat = 1;\n")))
    }),
    ("one_module_its_blocks_at_the_margin", |size| {
        one_module(&pieces(size, |n| {
            format!("pub struct S{n}: pub Type {{ a: /std/Nat }}\n")
        }))
    }),
    ("one_module_on_one_line", |size| {
        format!(
            "mod m {{ {}}}\n",
            pieces(size, |n| format!("pub let a{n}: /std/Nat = 1; "))
        )
    }),
];

fn pieces(size: usize, piece: fn(usize) -> String) -> String {
    (0..size).map(piece).collect()
}

/// A closed module whose first item is indented and whose `others` are as they come.
fn one_module(others: &str) -> String {
    format!("mod m {{\n    pub let x: /std/Nat = 1;\n{others}}}\n")
}

/// Each shape read as a module at four sizes, each double the last: what the parse allocated and in how many allocations, beside `whole`, the control that holds nothing broken. A reading that goes over a text once doubles with it. Both repeat from run to run, where a time moves with the machine; a walk that allocates nothing is in neither, since nothing counts what the parser reads.
///
/// # Its records
///
/// `cargo xbench report recovery_slopes` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn recovery_slopes() {
    for (name, shape) in SHAPES {
        for multiple in [1, 2, 4, 8] {
            let size = 500 * multiple;
            let source = Source::inline(shape(size));
            let parsed = phase(&[], || Module::parse(&source).is_ok());
            let memory = parsed
                .profile
                .summaries
                .iter()
                .find(|summary| summary.name == PARSE)
                .expect("a parse opens its span")
                .memory
                .expect("the bench counts what a span takes");

            let size = Some(size as u64);
            read(
                &format!("{name}/x{multiple}/allocated"),
                Measure::Bytes,
                size,
                memory.allocated,
            );
            read(
                &format!("{name}/x{multiple}/allocations"),
                Measure::Allocations,
                size,
                memory.allocations,
            );
        }
    }
}
