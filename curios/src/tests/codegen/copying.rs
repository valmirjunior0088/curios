//! Small suspension programs stay bounded before downstream optimization and run through both backend paths.

use {
    crate::test_support::*,
    curios_binaryen::{NameSection, optimize},
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_wasm::{Names, to_bytes},
};

#[test]
fn small_suspension_programs_do_not_expand_into_callback_families() {
    for (source, ceiling, status, output, errors) in [
        (
            r#"/std/print("Hello, world!\n")"#,
            128 * 1024,
            0,
            b"Hello, world!\n".as_slice(),
            b"".as_slice(),
        ),
        (
            "/std/Io/bind(/std/Io/Future/new(@{}), (f) => /std/Io/Future/wait(f))",
            64 * 1024,
            1,
            curios_abi::DEADLOCK.as_bytes(),
            curios_abi::DEADLOCK.as_bytes(),
        ),
        (
            "/std/Io/yield()",
            64 * 1024,
            0,
            b"".as_slice(),
            b"".as_slice(),
        ),
    ] {
        let (module, foreigns) = compile_raw_program(source);
        let raw =
            to_bytes(&module, Names::Written).expect("the module keeps to its engines' limits");
        // Names are retained, as on the browser path. These coarse ceilings leave room for ordinary emission changes while rejecting replicated suspension callback families.
        assert!(
            raw.len() < ceiling,
            "{source}: {} raw bytes reaches the {ceiling}-byte ceiling",
            raw.len()
        );
        let engine = test_engine();
        for bytes in [raw.clone(), optimize(raw, NameSection::Kept)] {
            let code =
                curios_cranelift::compile(engine, &bytes).expect("module validates and compiles");
            let compiled = Compiled::of(code, foreigns.clone());
            let (host, io) = MockHost::builder().build();
            assert_eq!(
                compiled
                    .run(host, ForeignBindings::empty())
                    .expect("module executes"),
                status,
                "{source}"
            );
            assert_eq!(io.output(), output, "{source}");
            assert_eq!(io.errors(), errors, "{source}");
        }
    }
}

/// A program that prints carries no way to write a path: a print that fails names its own stream, so it shows why the write failed and nothing of what an operation may have been asked of.
#[test]
fn a_program_that_prints_carries_no_way_to_write_a_path() {
    let wat = wat("/std/print(/std/Nat/to_str(/std/List/length(/std/Proc/args()!)))");
    let carried = functions(&wat)
        .iter()
        .map(|function| function.name)
        .filter(|name| {
            ["/Path", "(Path)", "/Subject", "(Subject)"]
                .iter()
                .any(|named| name.contains(named))
        })
        .collect::<Vec<_>>();
    assert!(carried.is_empty(), "{carried:?}");
}
