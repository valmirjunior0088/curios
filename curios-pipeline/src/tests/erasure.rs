//! What erasure carries into a program's module, and what a repeated compilation restores unmutated.

use {
    super::test_support::*,
    crate::*,
    curios_anf::{Analysis, Rhs, Statement, test_support::*},
    curios_module::RootSource,
    curios_wasm::{Names, to_bytes},
};

#[test]
fn repeated_compilation_restores_an_unmutated_anf_prefix() {
    let source = "let subject : /std/Nat = /std/Nat/add(20, 22);
/std/Io/pure(())";
    let first = compile(source).unwrap();
    let second = compile(source).unwrap();
    assert_eq!(
        to_bytes(&first, Names::Written).expect("the module keeps to its engines' limits"),
        to_bytes(&second, Names::Written).expect("the module keeps to its engines' limits")
    );
}

/// [`Rung::ALL`], [`Stage::rung`] and the driver's emission order are three spellings of one fact, and only `rung` is forced by the compiler when a stage is added: a rung missing from `ALL` would leave `wonder --stage`'s roster silently incomplete, and one out of order would list the rungs as the driver does not emit them. One compile pins all three to each other.
#[test]
fn every_stage_is_observed_once_in_the_order_of_every_rung() {
    let entrypoint = entrypoint_of(
        "let subject : /std/Nat = /std/Nat/add(20, 22);
/std/Io/pure(())",
    );
    let mut seen = Vec::new();

    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| seen.push(stage.rung()),
    )
    .unwrap();

    assert_eq!(seen, Rung::ALL);
}

#[test]
fn meta_free_prelude_program_compiles_without_overflow() {
    // A meta-free entrypoint (no holes) compiled over the whole prelude: an N-deep nested term would overflow the stack during construction and in every pass, and the flat `curios_core::Definitions`/`curios_anf::Module` representation lowers it end-to-end to wasm without overflow.
    let source = r#"
        let id(A : Type, a : A) -> A => a;
        let subject : /std/Nat = id(/std/Nat, 5);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn dead_user_definition_is_still_typechecked() {
    // A user-authored top-level binding the body never references is still type-checked (every item is, before any reachability is considered), so its error is reported. (`write` returns a `Try` over `Io`, which `Bytes` mismatches.)
    let error = typecheck(
        r#"
        let dead : /std/Bytes = /std/Io/write(/std/Proc/stdout, /std/Str/to_bytes("x"));
        /std/print("ok")
        "#,
    )
    .unwrap_err();

    assert!(error.contains("mismatch"), "unexpected error: {error}");
}

#[test]
fn a_program_links_the_library_its_entry_reaches() {
    // The entrypoint pulls in string formatting, so the program links the library behind it — every construct the corpus uses — and what was erased an item at a time verifies as one module.
    let module = erase_to_anf(r#"/std/Fmt/print("hello")"#);
    assert!(
        module.functions().len() > 100,
        "the program linked the library it reaches: {} functions",
        module.functions().len()
    );
}

/// A program that constructs or matches a declaration's values holds the declaration's row and nothing of what its type former erased to: `/std/Cli/Alternative` is a parameterised type, whose former erases to a function no program applies.
#[test]
fn a_program_holds_a_declarations_row_without_its_type_former() {
    let module = erase_to_anf(
        r#"
        let held : /std/Cli/Alternative(/std/Nat) =
            /std/Cli/Alternative { long = "depth", help = "how deep", value = 2 };
        /std/print(/std/Nat/to_str(held.value))
        "#,
    );
    let alternative = "/std/Cli/Alternative";

    assert!(
        module
            .products()
            .iter()
            .any(|schema| schema.debug_name.as_deref() == Some(alternative)),
        "the program holds no row of {alternative}"
    );
    assert!(
        !module
            .functions()
            .iter()
            .flatten()
            .any(|function| function.debug_name.as_deref() == Some(alternative)),
        "the program links what {alternative}'s type former erased to"
    );
}

#[test]
fn arena_erasure_is_deterministic_across_compiles() {
    let source = "let subject : /std/Nat = /std/Nat/add(20, 22);
/std/Io/pure(())";
    let first = shape(&erase_to_anf(source));
    let second = shape(&erase_to_anf(source));
    assert_eq!(first, second);
}

#[test]
fn arena_erasure_stores_no_captures_for_the_prelude() {
    // Functions carry no capture lists anywhere in what a program links; free values are derived on demand. The analysis on the linked module is the witness that derivation covers every function.
    let module = erase_to_anf(
        "let subject : /std/Str = /std/Nat/to_str(7);
/std/Io/pure(())",
    );
    let analysis = Analysis::analyze(&module);
    let counted = module.function_ids().count();
    assert!(counted > 0);
    for function in module.function_ids() {
        let _ = analysis.free_values(function);
    }
}

#[test]
fn arena_erasure_handles_deep_input_on_the_default_stack() {
    // A wide flat block (the shape an N-deep nesting would overflow on); erasure, verification, and printing all stay on the default test-thread stack. Sized so quadratic *elaboration* cost — shared by both paths and out of erasure's scope — stays testable.
    const BINDINGS: usize = 500;

    let mut source = String::new();
    for index in 0..BINDINGS {
        source.push_str(&format!("let x{index} = {index} + 1;\n"));
    }
    source.push_str("/std/Io/pure(())");
    let module = erase_to_anf(&source);

    // Printing is half of what must survive the depth, so the deep module is still rendered.
    let _ = module.to_string();

    // What the fixture erased to is asked of the entry block, not of the module: the module carries every item the program linked, so a module-wide scan for an addition may answer about one of the library's and pass with the fixture erased to nothing. Each binding is still an `Apply` of `/sys/Nat/add` at this rung — inlining is a later stage's — and the statements of the closing `Io/pure(())` follow them.
    let entry = module
        .block(module.entry().expect("the program has an entry"))
        .expect("the entry block is live");
    assert!(entry.statements.len() >= BINDINGS);
    assert!(
        entry
            .statements
            .iter()
            .take(BINDINGS)
            .all(|&statement| matches!(
                module.statement(statement),
                Some(Statement::Let {
                    rhs: Rhs::Apply { .. },
                    ..
                })
            ))
    );
}

/// A method called by its path is the projection off its witness from elaboration on: the dictionary's method, applied, with no definition of the method to call. A call of one at top level would call a closure the effect summary cannot see, so pruning would keep it and everything it reaches — `curios`'s `a_trivial_program_retains_none_of_the_parser_web` is the program that measures the cost.
#[test]
fn a_method_call_erases_to_the_projection_it_is() {
    let source = r#"
        use /std/{Nat}
        pub concept Twice(A: Type): pub Type {
            twice(A) -> A,
        }
        satisfy Twice(Nat) {
            twice(n) => n + n,
        }
        let subject : /std/Nat = Twice/twice(21);
        /std/Io/pure(())
    "#;

    let (anf, _) = compile_printed_stages(source).unwrap();

    // No definition of the method exists, so nothing names it, called or defined.
    let named = anf
        .lines()
        .filter(|line| line.contains("$/Twice/twice"))
        .collect::<Vec<_>>();
    assert!(
        named.is_empty(),
        "the method is named as a definition: {named:#?}"
    );
}

/// A unit of two values its erasure gives up on: `counted`, a count down by a definition the certifier judges total, and `climbed`, a count up to a bound by one it does not, reached through `outer`.
const COUNTS: &str = "use /std/{Nat}

let count(n: Nat, acc: Nat) -> Nat =>
    match n
    | 0 => acc
    | p + 1 => count(p, acc + 1)
    end;

let up(i: Nat, n: Nat) -> Nat =>
    match i < n
    | true => up(i + 1, n)
    | false => i
    end;

let outer(i: Nat) -> Nat => up(i, 10000000);

pub let counted: Nat = count(10000000, 0);

pub let climbed: Nat = outer(0);
";

/// A program links of its scope what it reaches and nothing for its own sake: an entry naming neither of `/lib`'s values links neither, `climbed`, which may not end, no more than `counted`.
#[test]
fn a_program_links_no_value_of_its_scope_it_does_not_reach() {
    let anf = anf_with_units(&[("lib", COUNTS)], r#"/std/print("done")"#);

    for (computes, linked) in [("climbed", "$/lib/up("), ("counted", "$/lib/count(")] {
        assert!(
            !anf.contains(linked),
            "`{computes}` is linked though nothing names it:\n{anf}"
        );
    }
}
