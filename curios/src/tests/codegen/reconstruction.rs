//! Reconstruction disappears before lowering, and recursive transfers remain tail calls or loop backedges through raw and optimized Wasm.

use {
    crate::test_support::*,
    curios_abi::ForeignStore,
    curios_binaryen::{NameSection, optimize},
    curios_common::fill,
    curios_module::RootSource,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::Entrypoint,
    curios_wasm::{Names, to_bytes},
    std::collections::BTreeSet,
};

const HEADER: &str = "use /std/{Nat, Io, Box, Option, List, Proc, prove} use /std/Bool/{Holds}";
const EXACT: &str = r#"
def walk(n: Nat, seed: Nat) -> {Nat, Nat} =>
    match n
    | 0 => (seed, seed + 13)
    | k + 1 => let r = walk(k, (seed + 1) % 16777213); (r.0, r.1)
    end;
"#;
const PROOF: &str = r#"
def walk(n: Nat, seed: Nat) -> {at: Nat, low: Holds(0 <= at)} =>
    match n
    | 0 => (at = seed, low = prove())
    | k + 1 => let r = walk(k, (seed + 1) % 16777213); (at = r.at, low = prove())
    end;
"#;
const TYPE: &str = r#"
def walk(n: Nat, seed: Nat) -> {at: Nat, kind: Type} =>
    match n
    | 0 => (at = seed, kind = Nat)
    | k + 1 => let r = walk(k, (seed + 1) % 16777213); (at = r.at, kind = Nat)
    end;
"#;
const OPTIONAL: &str = r#"
def walk(n: Nat, seed: Nat) -> Option({at: Nat, seen: Nat, kind: Type}) =>
    match n
    | 0 => Option/some((at = seed, seen = seed + 13, kind = Nat))
    | k + 1 => match k
        | 0 => Option/none()
        | j + 1 => match walk(j, (seed + 2) % 16777213)
            | some(hit) => Option/some((at = hit.at, seen = hit.seen, kind = Nat))
            | none() => Option/none()
            end
        end
    end;
"#;

struct Fixture {
    erased: curios_anf::Module,
    cps: curios_cps::Module,
    wasm: curios_wasm::Module,
    foreigns: ForeignStore,
}

fn compile(source: &str) -> Fixture {
    let entrypoint = source.parse::<Entrypoint>().expect("fixture parses");
    let mut erased = None;
    let mut cps = None;
    let (wasm, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| match stage {
            Stage::AnfOptm(module) => erased = Some(module.clone()),
            Stage::CpsOptm(module) => cps = Some(module.clone()),
            _ => {}
        },
    )
    .expect("fixture compiles");
    Fixture {
        erased: erased.unwrap(),
        cps: cps.unwrap(),
        wasm,
        foreigns,
    }
}

fn tail_erased(fixture: &Fixture) {
    let module = &fixture.erased;
    let function = module
        .function_ids()
        .find(|&id| module.function(id).unwrap().debug_name.as_deref() == Some("/walk"))
        .expect("runtime input keeps the walk live");
    let mut blocks = vec![module.function(function).unwrap().body];
    let mut seen = BTreeSet::new();
    let mut calls = 0;
    while let Some(id) = blocks.pop() {
        if !seen.insert(id) {
            continue;
        }
        let block = module.block(id).unwrap();
        for (i, &id) in block.statements.iter().enumerate() {
            let Some(curios_anf::Statement::Let { result, rhs }) = module.statement(id) else {
                continue;
            };
            blocks.extend(rhs.sub_blocks());
            if matches!(rhs, curios_anf::Rhs::Apply { callee: curios_anf::Atom::Function(callee), .. } if *callee == function)
            {
                calls += 1;
                assert_eq!(
                    i + 1,
                    block.statements.len(),
                    "nothing reconstructs after recursion: {module}"
                );
                assert!(
                    matches!(block.terminator, curios_anf::Terminator::Return(curios_anf::Atom::Value(value)) if value == *result),
                    "the block immediately returns its recursive call: {module}"
                );
            }
        }
    }
    assert!(calls > 0, "the fixture retains a recursive transfer");
}

fn cps_nodes(
    module: &curios_cps::Module,
    root: curios_cps::NodeId,
) -> BTreeSet<curios_cps::NodeId> {
    let mut work = vec![root];
    let mut seen = BTreeSet::new();
    while let Some(id) = work.pop() {
        if !seen.insert(id) {
            continue;
        }
        match module.node(id).unwrap() {
            curios_cps::Node::LetValue { next, .. }
            | curios_cps::Node::LetIntrinsic { next, .. } => work.push(*next),
            curios_cps::Node::LetFun { body, .. } => work.push(*body),
            curios_cps::Node::LetCont {
                continuations,
                body,
            } => {
                work.push(*body);
                work.extend(
                    continuations
                        .iter()
                        .map(|&id| module.continuation(id).unwrap().body),
                );
            }
            _ => {}
        }
    }
    seen
}

fn loop_cont(fixture: &Fixture) {
    let module = &fixture.cps;
    assert!(
        !module
            .live_functions()
            .any(|(_, f)| f.debug_name.as_deref() == Some("/walk")),
        "the one-caller walk is contified: {module}"
    );
    let target = module
        .continuation_ids()
        .find(|&id| module.continuation(id).unwrap().debug_name.as_deref() == Some("/walk"))
        .expect("the contified walk retains its loop");
    let nodes = cps_nodes(module, module.continuation(target).unwrap().body);
    assert!(nodes.iter().any(|&id| matches!(module.node(id), Some(curios_cps::Node::ApplyCont(edge)) if edge.target == target)), "the loop has a backedge: {module}");
    let wat = fixture.wasm.to_string();
    let functions = functions(&wat);
    let hot_functions = functions
        .iter()
        .filter(|f| f.body.contains("16777213"))
        .collect::<Vec<_>>();
    assert!(!hot_functions.is_empty());
    assert!(
        hot_functions.iter().any(|f| f.body.contains("loop ")),
        "the raw Wasm contains the recovered loop"
    );
}

fn run_both(fixture: &Fixture, cases: &[(&[&str], &str)]) {
    let raw =
        to_bytes(&fixture.wasm, Names::Written).expect("the module keeps to its engines' limits");
    let engine = test_engine();
    for bytes in [raw.clone(), optimize(raw, NameSection::Kept)] {
        let code =
            curios_cranelift::compile(engine, &bytes).expect("raw and optimized modules validate");
        let compiled = Compiled::of(code, fixture.foreigns.clone());
        for &(args, expected) in cases {
            let (host, io) = MockHost::builder().args(named(args)).build();
            assert_eq!(compiled.run(host, ForeignBindings::empty()), Ok(0));
            assert_eq!(io.output(), expected.as_bytes());
            assert!(io.errors().is_empty());
        }
    }
}

#[test]
fn exact_products_recur_as_loops_before_downstream_optimization() {
    let fixture = compile(&fill!(
        "${HEADER}${EXACT} def main() -> Io({}) => let n = 100000 + List/length(/std/Proc/args()!); let r = walk(n, 7); /std/print(Nat/to_str(r.0 + r.1)); main()",
        HEADER,
        EXACT
    ));
    tail_erased(&fixture);
    loop_cont(&fixture);
    run_both(&fixture, &[(&[], "200027"), (&["argument"], "200029")]);
}

#[test]
fn a_types_retained_slot_does_not_cost_a_frame_per_step() {
    let fixture = compile(&fill!(
        "${HEADER}${TYPE} def main() -> Io({}) => let n = 100000 + List/length(/std/Proc/args()!); let r = walk(n, 7); /std/print(Nat/to_str(r.at)); main()",
        HEADER,
        TYPE
    ));
    tail_erased(&fixture);
    loop_cont(&fixture);
    run_both(&fixture, &[(&[], "100007"), (&["argument"], "100008")]);
}

#[test]
fn a_nested_reconstruction_preserves_both_constructor_outcomes() {
    let fixture = compile(&fill!(
        r#"${HEADER}${OPTIONAL}
        def main() -> Io({}) =>
        let n = 100000 + List/length(/std/Proc/args()!);
        match walk(n, 7)
        | some(hit) => let _ = /std/print(Nat/to_str(hit.at))!; let _ = /std/print("/")!; /std/print(Nat/to_str(hit.seen))
        | none() => /std/print("none")
        end;
        main()
        "#,
        HEADER,
        OPTIONAL
    ));
    tail_erased(&fixture);
    loop_cont(&fixture);
    run_both(&fixture, &[(&[], "100007/100020"), (&["argument"], "none")]);
}

#[test]
fn an_escaping_walk_with_multiple_callers_keeps_a_tail_recursive_function() {
    let fixture = compile(&fill!(
        r#"${HEADER}${PROOF}
        def main() -> Io({}) =>
        let holder = Box/new(walk)!;
        let indirect = Box/get(holder)!;
        let n = List/length(/std/Proc/args()!);
        let a = walk(n, 7);
        let b = walk(n + 1, 11);
        let c = indirect(n + 2, 19);
        /std/print(Nat/to_str(a.at + b.at + c.at));
        main()
        "#,
        HEADER,
        PROOF
    ));
    tail_erased(&fixture);
    let module = &fixture.cps;
    let (function, definition) = module
        .live_functions()
        .find(|(_, f)| f.debug_name.as_deref() == Some("/walk"))
        .expect("storing the walk keeps its function boundary");
    let nodes = cps_nodes(module, definition.body);
    let mut calls = 0;
    for id in nodes {
        if let Some(curios_cps::Node::ApplyFun {
            callee: curios_cps::Callee::Known(callee),
            return_to,
            ..
        }) = module.node(id)
            && *callee == function
        {
            calls += 1;
            assert_eq!(*return_to, definition.return_cont);
        }
    }
    assert!(calls > 0);
    let wat = fixture.wasm.to_string();
    let functions = functions(&wat);
    let recursive = functions
        .iter()
        .filter(|f| f.body.contains("16777213") && f.self_calls() > 0)
        .collect::<Vec<_>>();
    assert!(!recursive.is_empty(), "raw Wasm retains direct recursion");
    for f in recursive {
        assert_eq!(
            f.self_calls(),
            f.body.matches(&format!("return_call {}", f.name)).count(),
            "every self call is tail: {}",
            f.body
        );
    }
    run_both(&fixture, &[(&[], "40"), (&["argument"], "43")]);
}

#[test]
fn overwriting_an_ordinary_numeric_field_changes_the_answer() {
    let fixture = compile(&fill!(
        r#"${HEADER}
        def walk(n: Nat) -> {at: Nat, real: Nat} => match n
            | 0 => (at = 7, real = 9)
            | k + 1 => let r = walk(k); (at = r.at, real = 0)
            end;
        def entry() -> /std/Io({}) =>
            let n = List/length(/std/Proc/args()!);
            let r = walk(n);
            /std/print(Nat/to_str(r.real));
        entry()
        "#,
        HEADER
    ));
    run_both(
        &fixture,
        &[
            (&[], "9"),
            (&["argument"], "0"),
            (&["argument", "argument"], "0"),
        ],
    );
}
