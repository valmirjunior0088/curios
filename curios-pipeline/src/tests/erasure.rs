//! What erasure carries into a program's module, and what a repeated compilation restores unmutated.

use {
    super::test_support::*,
    crate::*,
    curios_anf::{Analysis, Atom, Rhs, Statement, test_support::*},
    curios_surface::RootSource,
    curios_wasm::{Names, to_bytes},
};

#[test]
fn repeated_compilation_restores_an_unmutated_anf_prefix() {
    let source = "def subject : /std/Nat = /std/Nat/add(20, 22);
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
        "def subject : /std/Nat = /std/Nat/add(20, 22);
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
    // A meta-free entrypoint (no holes) compiled over the whole prelude: an N-deep nested term would overflow the stack during construction and in every pass, and the flat `curios_core::Declarations`/`curios_anf::Module` representation compiles it end-to-end to wasm without overflow.
    let source = r#"
        def id(A : Type, a : A) -> A => a;
        def subject : /std/Nat = id(/std/Nat, 5);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn dead_user_definition_is_still_typechecked() {
    // A user-authored top-level binding the body never references is still type-checked (every item is, before any reachability is considered), so its error is reported. (`write` returns a `Try` over `Io`, which `Bytes` mismatches.)
    let error = typecheck(
        r#"
        def dead : /std/Bytes = /std/Io/write(/std/Proc/stdout, /std/Str/to_bytes("x"));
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
        def held : /std/Cli/Alternative(/std/Nat) =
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
    let source = "def subject : /std/Nat = /std/Nat/add(20, 22);
/std/Io/pure(())";
    let first = shape(&erase_to_anf(source));
    let second = shape(&erase_to_anf(source));
    assert_eq!(first, second);
}

#[test]
fn arena_erasure_stores_no_captures_for_the_prelude() {
    // Functions carry no capture lists anywhere in what a program links; free values are derived on demand. The analysis on the linked module is the witness that derivation covers every function.
    let module = erase_to_anf(
        "def subject : /std/Str = /std/Nat/to_str(7);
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
        def subject : /std/Nat = Twice/twice(21);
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

def count(n: Nat, acc: Nat) -> Nat =>
    match n
    | 0 => acc
    | p + 1 => count(p, acc + 1)
    end;

def up(i: Nat, n: Nat) -> Nat =>
    match i < n
    | true => up(i + 1, n)
    | false => i
    end;

def outer(i: Nat) -> Nat => up(i, 10000000);

pub def counted: Nat = count(10000000, 0);

pub def climbed: Nat = outer(0);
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

/// How often a program that reads `body`, over a natural `n` known as it runs, writes a call of its own `f`, declared by `declared`: read off what it erases to, before any optimizer.
fn calls_of_f(declared: &str, body: &str) -> usize {
    let module = erase_to_anf(&format!(
        r#"
        use /std/{{Nat, Str, Char, List}}
        {declared}
        def read(n: Nat) -> Nat => {body};
        def entry() -> /std/Io({{}}) =>
            let given = List/length(/std/Proc/args()!);
            /std/print(Nat/to_str(read(given)));
        entry()
        "#
    ));

    module
        .statements()
        .iter()
        .flatten()
        .filter(|statement| {
            matches!(
                statement,
                Statement::Let { rhs: Rhs::Apply { callee: Atom::Function(callee), .. }, .. }
                    if module
                        .function(*callee)
                        .is_some_and(|function| function.debug_name.as_deref() == Some("/f"))
            )
        })
        .count()
}

/// A scrutinee that computes is computed once, whatever its arms read of it, and so is each value of a tuple written in place: a name for the whole beside a case or under a guard, a field, a string, a guard's own pattern. The first two rows read it once with no `let` of the compiler's.
#[test]
fn a_scrutinee_that_computes_is_computed_once_whatever_its_arms_read() {
    let number = "def f(n: Nat) -> Nat => n + 1;";
    let pair = "def f(n: Nat) -> {Nat, Nat} => (n, n + 1);";
    let text = "def f(n: Nat) -> Str => Nat/to_str(n);";
    let unit = "def f(n: Nat) -> {} => match n | 0 => () | _ => () end;";
    let character = "def f(n: Nat) -> Char => match n | 0 => 'a' | _ => 'b' end;";
    let structure = "struct P: Type { a: Nat, b: Nat }
        def f(n: Nat) -> P => P { a = n, b = n + 1 };";
    let wrapped = "induct Wrap: Type | wrap(k: Nat) end
        def f(n: Nat) -> Wrap => Wrap/wrap(n);";

    for (declared, body) in [
        (number, "match f(n) | 0 => 1 | k + 1 => k end"),
        (number, "match f(n) | m => m * m end"),
        (number, "match f(n) | 0 => 1 | m => m + 1 end"),
        (number, "match f(n) | m, m * m > 9 => m | m => m + 1 end"),
        (
            number,
            "match f(n) | 0 => 1 | m, m > 5 => m | m => m + 1 end",
        ),
        (pair, "match f(n) | (a, b) => a + b end"),
        (pair, "match f(n) | (0, b) => b | (a, b) => a + b end"),
        (pair, "match f(n).0 | 0 => 1 | m => m + 1 end"),
        (pair, "match | let (0, b) = f(n) => b | _ => 1 end"),
        (pair, "match f(n) | (_, _) => 1 end"),
        (structure, "match f(n) | P { a, b } => a + b end"),
        (unit, "match f(n) | _ => 1 end"),
        (unit, "match f(n) | () => 1 end"),
        (structure, "match f(n) | P {} => 1 end"),
        (character, "match f(n) | 'a' => 1 | c => Char/to_nat(c) end"),
        (wrapped, "let wrap(k) = f(n); k * k"),
        (
            number,
            "match (f(n), n) | (0, _) => 1 | (m, _) => m + 1 end",
        ),
        (number, "match (f(n), n) | (0, _) => 1 | p => p.0 + 1 end"),
        (
            number,
            "match (f(n), n) | (m, _), m > 5 => m | (m, _) => m + 1 end",
        ),
        (
            number,
            "match (n, f(n)) | (0, _) => 1 | (_ + 1, 0) => 2 | (_ + 1, m) => m end",
        ),
        (
            number,
            "match ((f(n), n), n) | ((0, _), _) => 1 | ((m, _), _) => m end",
        ),
        (
            number,
            "match (x = f(n), y = n) | (x = 0, y = _) => 1 | (x = m, y = _) => m end",
        ),
        (
            pair,
            "match (f(n), n) | ((a, b), 0) => a | ((a, b), _) => a + b end",
        ),
        (
            text,
            r#"Str/length(match f(n) | "a" => "c" | other => other end)"#,
        ),
    ] {
        assert_eq!(calls_of_f(declared, body), 1, "{body}");
    }
}

/// Whether a call runs is told from the match and not from which of its arms are written: a scrutinee that comes to one case is computed once with the other's arm and once without it, whatever the call does on its way and however often the arm names its part.
#[test]
fn an_arm_left_out_changes_no_call() {
    let number = "def f(n: Nat) -> Nat => n + 1;";
    let answered = "def spin(n: Nat) -> Nat => spin(n);
        def f(n: Nat) -> /std/Bool => let _ = spin(n); true;";

    for (declared, body, other) in [
        (number, "match f(n) | k + 1 => k * k OTHER end", "| 0 => 1"),
        (answered, "match f(n) | true => 1 OTHER end", "| false => 2"),
    ] {
        for written in [other, ""] {
            let body = body.replace("OTHER", written);
            assert_eq!(calls_of_f(declared, &body), 1, "{body}");
        }
    }
}

/// An arm's goal and its facts are read off the scrutinee as it is written, where a name in another arm has it computed ahead of the match.
#[test]
fn a_goal_that_names_a_computed_scrutinee_is_read_at_each_case() {
    let source = r#"
        use /std/{Nat, Eq, prove}
        use /std/Bool/{False, Holds}
        def f(n: Nat) -> Nat => match n | 0 => 1 | k + 1 => k end;
        def nought(n: Nat, below: Holds(f(n) < 1)) -> Eq()(f(n), 0) =>
            match f(n) | 0 => Eq/refl() | m => match prove(@False) end end;
        /std/print("ok")
        "#;

    typecheck(source).unwrap();
}

/// The side an equation's payload stands for is computed once, however often the arm names the payload: the index was written once, by the author of the equation, and the arm names what it is. A side that adds to what computes is no literal, and is computed once as well.
#[test]
fn an_equations_payload_is_computed_once_whatever_its_arm_reads() {
    let declared = "use /std/{Eq}
        def f(n: Nat) -> Nat => n * n;
        def kept(n: Nat) -> Eq()(f(n), f(n)) => Eq/refl();";

    for (body, computed) in [
        ("match kept(n) | refl(@z) => z end", 1),
        ("match kept(n) | refl(@z) => z + z end", 1),
        (
            "match kept(n) | refl(@z) => match n | 0 => z | k + 1 => z + k end end",
            1,
        ),
        ("match kept(n) | refl() => f(n) + f(n) end", 2),
    ] {
        assert_eq!(calls_of_f(declared, body), computed, "{body}");
    }

    let added = declared.replace("Eq()(f(n), f(n))", "Eq()(f(n) + 1, f(n) + 1)");
    assert_eq!(
        calls_of_f(&added, "match kept(n) | refl(@z) => z + z end"),
        1
    );
}
