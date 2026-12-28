//! A foreign declaration's Wasm import, and the namespace it shares with `/sys`.

use {
    super::test_support::*,
    crate::Judging,
    curios_abi::{WireResults, WireReturn, WireType},
    curios_common::fill,
};

#[test]
fn declaration_produces_a_wasm_import() {
    // Must actually *run* `frobnicate` — a foreign call yields a description (`Io(Nat)`), and one the program never forces is pruned by `curios_anf::optimize` along with its import, before codegen ever sees it.
    let module = compile(
        r#"
            foreign frobnicate(Nat, Bytes) -> Nat;
            def entry() -> /std/Io({}) =>
                let n = frobnicate(5, 0x[0x00, 0x01])!;
                /std/print(/std/Nat/to_str(n));
            entry()
        "#,
    )
    .unwrap();

    assert!(
        module
            .imports()
            .iter()
            .any(|(namespace, name, _)| namespace == "ffi" && name == "/frobnicate"),
        "expected an ffi./frobnicate import, got {:?}",
        module.imports()
    );
}

/// What a package's manifest says a module answers is held to the rows its own unit declares, where the unit is compiled: a claim on a `foreign` the unit declares passes, and one on no declaration is refused against the ones it does declare.
#[test]
fn a_claim_is_held_to_a_declaration_of_its_own_unit() {
    let library = "pub foreign sha256(Bytes) -> Bytes;\n";
    let claiming = |declaration: &str| {
        mounted("crypto", library).answering([(declaration.to_string(), "sha2".to_string())])
    };

    compile_each(&[&claiming("/crypto/sha256")]).expect("a claim on a declaration of the unit");

    let refusal = compile_each(&[&claiming("/crypto/sha265")])
        .err()
        .expect("a claim on no declaration");

    assert!(
        refusal.contains(
            "the foreign row `sha2` says an export answers `/crypto/sha265`\n│  `/crypto` declares no such `foreign`\n│  it declares: `/crypto/sha256`"
        ),
        "{refusal}"
    );
}

/// A program is handed the rows it reaches and no other: a row a unit declares and nothing calls asks its embedder for nothing.
#[test]
fn a_program_is_handed_the_rows_it_reaches() {
    let entry = entrypoint_of(
        r#"
            foreign reached(Nat) -> Nat;
            foreign unreached(Nat) -> Nat;
            def entry() -> /std/Io({}) =>
                let n = reached(5)!;
                /std/print(/std/Nat/to_str(n));
            entry()
        "#,
    );
    let (_, foreigns) = crate::compile_with_prelude(
        &Judging::default(),
        &entry,
        &curios_surface::RootSource::none(),
        |_| {},
    )
    .expect("the program compiles");

    assert!(foreigns.get("/reached").is_some());
    assert!(foreigns.get("/unreached").is_none());
}

/// Two rows alike but for their results' labels are handed over each labelled as it is written, whichever is called first: a host in JavaScript answers a record by its labels, and a row is read off a type, which a memo would answer under the other's were the labels no part of it.
#[test]
fn rows_alike_but_for_their_labels_are_each_handed_over_as_written() {
    for (one, other) in [("first", "second"), ("second", "first")] {
        let entry = entrypoint_of(&fill!(
            r#"
            foreign first() -> {status: Nat, bytes: Bytes};
            foreign second() -> {code: Nat, data: Bytes};
            def entry() -> /std/Io({}) =>
                let _ = ${one}()!;
                let _ = ${other}()!;
                /std/print("");
            entry()
        "#,
            one,
            other
        ));
        let (_, foreigns) = crate::compile_with_prelude(
            &Judging::default(),
            &entry,
            &curios_surface::RootSource::none(),
            |_| {},
        )
        .expect("the program compiles");

        for (name, labels) in [
            ("/first", ["status", "bytes"]),
            ("/second", ["code", "data"]),
        ] {
            let row = foreigns.get(name).expect("each row is reached");
            let [number, bytes] = labels.map(str::to_string);

            assert_eq!(
                row.signature().returns,
                WireReturn::Answers(WireResults::record(
                    (number, WireType::Nat),
                    (bytes, WireType::Bytes),
                    Vec::new()
                )),
                "{name}, where {one} is called first"
            );
        }
    }
}

#[test]
fn a_library_row_and_a_program_row_import_by_the_names_they_are_declared_under() {
    // Must actually run both — an unforced description is pruned before codegen ever sees it (see the note above).
    let module = compile(
        r#"
            foreign frobnicate(Nat) -> Nat;
            def entry() -> /std/Io({}) =>
                let _ = /std/Io/Try/run(/std/Io/write(/std/Proc/stdout, 0x[0x00]))!;
                let n = frobnicate(5)!;
                /std/print(/std/Nat/to_str(n));
            entry()
        "#,
    )
    .unwrap();

    let imports = module.imports();

    assert!(
        imports.iter().any(|(namespace, name, _)| namespace == "ffi"
            && name == "/std/internal/Handle/handle_write"),
        "expected an ffi./std/internal/Handle/handle_write import, got {imports:?}"
    );
    assert!(
        imports
            .iter()
            .any(|(namespace, name, _)| namespace == "ffi" && name == "/frobnicate"),
        "expected an ffi./frobnicate import, got {imports:?}"
    );
}

/// A row is a function of its operands, none included: one with no operand is called where its description is wanted and is no description itself, and one that does not return takes the type it yields into the same list, so it is called once.
#[test]
fn a_row_of_no_operand_is_called() {
    typecheck(
        r#"
            foreign clock() -> Nat;
            foreign gone() -> Never;
            def called : /std/Io(/std/Nat) = clock();
            def held : () -> /std/Io(/std/Nat) = clock;
            def ended : /std/Io(/std/Nat) = gone();
            /std/Io/pure(())
        "#,
    )
    .expect("each is used as the function it is");

    let refusal = typecheck(
        r#"
            foreign clock() -> Nat;
            def description : /std/Io(/std/Nat) = clock;
            /std/Io/pure(())
        "#,
    )
    .expect_err("a function of no operand is no description");
    assert!(refusal.contains("type mismatch"), "{refusal}");
}

/// A report spells a call of a row as a call of its declaration, by the spelling resolution takes back to it where the reader stands: a child module's row under its path, where the bare label is another declaration's name beside the reader.
#[test]
fn a_report_spells_a_row_as_its_declaration_is_reached() {
    let (_directory, modules) = written_files(
        "row-spelling",
        &[
            (
                "lib.crs",
                "mod inner\n\nuse /std/{Eq, Io, Nat}\n\ndef deep(n: Nat) -> Io(Nat) => Io/pure(n);\n\ndef p: Eq()(inner/deep(1), deep(1)) = Eq/refl();\n",
            ),
            ("inner.crs", "pub foreign deep(Nat) -> Nat;\n"),
        ],
    );

    let refusal = compile_modules(&modules)
        .err()
        .expect("the two calls are not one");

    assert!(
        refusal.contains("expected: `Eq(@Io(Nat))(inner/deep(1), deep(1))`"),
        "{refusal}"
    );
}

/// A row no name its reader can write reaches is shown as the call they wrote that reaches it: a private row of the standard library, met through the function that calls it.
#[test]
fn a_row_its_reader_cannot_reach_is_shown_as_the_call_that_reaches_it() {
    let refusal = typecheck(
        r#"
            use /std/{Eq, Io, Proc}
            pub def p: Eq()(Proc/args(), Io/pure([])) = Eq/refl();
            /std/print("")
        "#,
    )
    .expect_err("the two descriptions are not one");

    assert!(
        refusal.contains(
            "expected: `Eq(@Io(/std/List(/std/Bytes)))(Proc/args(), Io/pure(@/std/List(/std/Bytes), []))`"
        ) && !refusal.contains("proc_args"),
        "{refusal}"
    );
}
