//! Every round of the continuation optimizer closes on a module of well-formed structure: each program of the corpus lowered to Curios/CPS as the pipeline lowers it, its [`Rounds`] run one at a time, the module held to its structure at each close and verified whole once they settle.

use {
    curios_cps::{ROUND_LIMIT, Rounds, test_support::*},
    curios_module::RootSource,
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::Entrypoint,
    std::{
        collections::BTreeSet,
        fs,
        panic::{self, AssertUnwindSafe},
        path::Path,
    },
};

/// One `#[test]` per program of the corpus, named by its file, and the roster [`every_program_of_the_corpus_is_rostered`] holds the directory to.
macro_rules! programs {
    ($($name:ident => $path:literal),* $(,)?) => {
        $(
            #[test]
            fn $name() {
                rounds_close_well_formed(include_str!(concat!(
                    env!("CARGO_MANIFEST_DIR"),
                    "/../programs/",
                    $path
                )));
            }
        )*

        /// Each program's path under `programs/`.
        const ROSTER: &[&str] = &[$($path),*];
    };
}

programs! {
    big_lcg => "big_lcg/big_lcg.crs",
    chain => "chain/chain.crs",
    churn => "churn/churn.crs",
    dependent_vectors => "dependent_vectors.crs",
    flt_hot_loop => "flt_hot_loop.crs",
    hello_world => "hello_world.crs",
    json_round_trip => "json_round_trip.crs",
    lcg => "lcg/lcg.crs",
    monad_io => "monad_io.crs",
    monad_result => "monad_result.crs",
    monad_suspend => "monad_suspend.crs",
    parse_bindless => "parse_bindless.crs",
    parse_digits => "parse_digits.crs",
    parse_manual => "parse_manual.crs",
    parse_multibyte => "parse_multibyte.crs",
    rng_manual => "rng_manual.crs",
    rng_state => "rng_state.crs",
    rope_push_drop => "rope_push_drop.crs",
    rope_push_first => "rope_push_first.crs",
    rope_push_peek => "rope_push_peek.crs",
    sort_scattered => "sort_scattered.crs",
    spines => "spines/spines.crs",
    state_manual => "state_manual.crs",
    state_monad => "state_monad.crs",
    toml_round_trip => "toml_round_trip.crs",
    trees => "trees/trees.crs",
    walk => "walk/walk.crs",
    walk_mirror_baseline => "walk_mirror_baseline.crs",
    walk_mirror_flat_acc => "walk_mirror_flat_acc.crs",
    walk_mirror_held_scan => "walk_mirror_held_scan.crs",
    walk_mirror_indexed => "walk_mirror_indexed.crs",
    walk_mirror_inline_step => "walk_mirror_inline_step.crs",
}

/// What a compile is stopped with once it has handed over its Curios/CPS.
struct Lowered;

/// `source` lowered to Curios/CPS as the pipeline hands it to the optimizer, its rounds run until one settles, each round's close held to the module's structure and the settled module verified whole.
fn rounds_close_well_formed(source: &str) {
    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("a program of the corpus parses");
    // The compile is stopped where it hands over its Curios/CPS: past it the pipeline runs the optimizer itself, whose exit gate would name a broken pass before any round of this test could. An observer cannot stop a compile, so it keeps what it took and unwinds with a marker, which no panic hook reports, and any other panic goes on.
    let mut lowered = None;
    let stopped = panic::catch_unwind(AssertUnwindSafe(|| {
        compile_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            |stage| {
                if let Stage::Cps(module) = stage {
                    lowered = Some(module.clone());
                    panic::resume_unwind(Box::new(Lowered));
                }
            },
        )
    }));
    match stopped {
        Err(payload) if payload.is::<Lowered>() => {}
        Err(payload) => panic::resume_unwind(payload),
        Ok(compiled) => {
            compiled.expect("a program of the corpus compiles");
        }
    }
    let mut module = lowered.expect("a compile that emits hands over its Curios/CPS");

    let mut rounds = Rounds::default();
    let settled = (1..=ROUND_LIMIT).find(|round| {
        let settled = rounds.run(&mut module);
        if let Err(error) = verify_structure(&module) {
            panic!("round {round} closes on a module of broken structure: {error:?}");
        }
        settled
    });

    assert!(settled.is_some(), "the rounds settle within {ROUND_LIMIT}");
    // A pass that writes where it changes nothing has every pass before it run again over what none of them left work in.
    let generation = module.generation();
    rounds.run(&mut module);
    assert_eq!(
        module.generation(),
        generation,
        "a round over a settled module writes nothing"
    );
    if let Err(error) = module.verify() {
        panic!("the rounds settle on an invalid module: {error:?}");
    }
}

/// The roster names each program under `programs/`, a file of its own or the one of its directory, and nothing else.
#[test]
fn every_program_of_the_corpus_is_rostered() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../programs");
    let mut found = BTreeSet::new();
    for entry in fs::read_dir(&root).unwrap() {
        let path = entry.unwrap().path();
        let files = match path.is_dir() {
            true => fs::read_dir(&path)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .collect(),
            false => vec![path],
        };
        for file in files {
            if file.extension().is_some_and(|extension| extension == "crs") {
                found.insert(
                    file.strip_prefix(&root)
                        .unwrap()
                        .to_string_lossy()
                        .into_owned(),
                );
            }
        }
    }

    assert_eq!(
        found,
        ROSTER
            .iter()
            .map(|path| path.to_string())
            .collect::<BTreeSet<_>>()
    );
}

/// `spin` hands itself to `hand`, which `shrink` moves into it, and its one call from outside goes in the same pass, so the call left is `spin`'s own: moved into the place that calls it, `spin` would be moved into itself.
#[test]
fn a_function_handing_itself_to_a_helper_called_once_is_not_moved_into_itself() {
    rounds_close_well_formed(
        r#"
        use /std/{Str, Nat, List, Io, Proc, Fmt}
        use /std/Io/{Try}
        let hand(m: Nat, f: (Nat) -> Nat) -> Nat => f(m);
        let spin(m: Nat) -> Nat => hand(m, spin);
        let one(_n: Nat) -> Nat => 1;
        let execute() -> Try(Str, {}) =>
            let arguments = Proc/args()!;
            let n = List/length(arguments);
            let () = Fmt/print("%\n")(match one(n) | 0 => spin(n) | _ => n end)!;
            Try/pure(());
        execute()
        "#,
    );
}

/// Two chains of appends to a run of bytes, each begun before either goes on, so what the first fused removes is what the second's first append went on to.
#[test]
fn chains_of_appends_begun_one_inside_another_are_each_fused() {
    rounds_close_well_formed(
        r#"
        use /std/{Option, Str, Nat, Byte, Bytes, List, Io, Proc, Fmt}
        use /std/Io/{Try}
        let probe(r: Bytes, x: Byte, y: Byte) -> Nat =>
            let p = 0x[..r, x];
            let q = 0x[..r, y];
            let q2 = 0x[..q, x];
            let p2 = 0x[..p, y];
            Bytes/length(p2) * 10 + (match Bytes/eql(p2, q2) | true => 1 | false => 0 end);
        let execute() -> Try(Str, {}) =>
            let arguments = Proc/args()!;
            let input = match List/try_get(arguments, 0) | some(b) => b | none() => 0x[] end;
            let answer = match input
                | 0x[] => 0
                | 0x[x, ..more] => match more | 0x[] => 0 | 0x[y, ..rest] => probe(rest, x, y) end
                end;
            let () = Fmt/print("%\n")(answer)!;
            Try/pure(());
        execute()
        "#,
    );
}

/// `beside` is handed `add` at its one call, which `walk` binds in its own body, so a copy of the two made to name `add` would stand where the call from outside cannot name it.
#[test]
fn functions_calling_each_other_over_one_of_theirs_are_not_copied_into_themselves() {
    rounds_close_well_formed(
        r#"
        use /std/{Str, Nat, List, Io, Proc, Fmt}
        use /std/Io/{Try}
        let walk(n: Nat, seen: Nat) -> Nat =>
            let add(x: Nat) -> Nat => x * 2 + seen;
            match n | 0 => seen | p + 1 => beside(add, p, seen) end;
        let beside(f: (Nat) -> Nat, p: Nat, seen: Nat) -> Nat =>
            walk(p, f(seen)) * 3 + f(p);
        let execute() -> Try(Str, {}) =>
            let arguments = Proc/args()!;
            let n = List/length(arguments);
            let () = Fmt/print("%\n")(walk(n, n))!;
            Try/pure(());
        execute()
        "#,
    );
}
