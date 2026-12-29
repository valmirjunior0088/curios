//! An answer is held to the row it is linked to: its operands and what it comes back with must cross as the program declares them, which is refused where the two are linked rather than when a program first calls the row. And a module runs under the recorder its caller set, on the thread built for it, and one that is only described is validated and read.

use {
    super::*,
    crate::test_support::*,
    curios_abi::{
        ForeignFunction, ForeignStore, HostOp, Termination, WireResults, WireReturn, WireSignature,
        WireType,
    },
    curios_tracing::{Instrument, Origin, Recorder, Values, heard_by, profile},
    curios_wasm::Envelope,
    std::sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
    wasmtime::{Linker, ResourceLimiter},
};

/// A module exporting a memory as `memory` and a function answering an `i32` as `one`, whose body is `code`.
fn exporting(code: &[u8]) -> Vec<u8> {
    let body = u8::try_from(code.len()).expect("a body of a few bytes");

    [
        b"\0asm\x01\0\0\0".as_slice(),
        b"\x01\x05\x01\x60\x00\x01\x7f",
        b"\x03\x02\x01\x00",
        b"\x05\x03\x01\x00\x01",
        b"\x07\x10\x02\x06memory\x02\x00\x03one\x00\x00",
        &[0x0a, body + 2, 1, body],
        code,
    ]
    .concat()
}

/// A module is held to as many tables as a store takes, the fewest any engine states: the figure is a default of the engine's, which a release of it may move.
#[test]
fn a_store_takes_the_tables_a_module_is_held_to() {
    let guest = Guest::bounded(GUEST_HEAP);

    assert_eq!(guest.limits.tables(), Envelope::ENGINES.tables);
}

/// The array types are registered with the process's one engine, and asking for them by another is a defect, stopped where it is asked: a type of one engine is none of the other's.
#[test]
#[should_panic(expected = "the process has one engine")]
fn the_array_types_are_asked_for_by_the_engine_they_are_of() {
    array_types(test_engine());
    array_types(&Engine::default());
}

/// What a module exports is told in the order it states it, and only of a module the engine admits: one whose function answers nothing where its type says an `i32` is refused, though its export section reads as well.
#[test]
fn a_modules_exports_are_read_where_the_engine_admits_it() {
    let engine = test_engine();

    assert_eq!(
        module_exports(engine, &exporting(b"\x00\x41\x01\x0b")),
        Ok(vec!["memory".to_string(), "one".to_string()])
    );
    assert!(module_exports(engine, &exporting(b"\x00\x0b")).is_err());
}

/// A program's rows of one declaration, `name: (operand) -> result`.
fn declaring(name: &str, operand: WireType, result: WireType) -> ForeignStore {
    let mut store = ForeignStore::new();

    store.register(ForeignFunction {
        name: name.to_string(),
        signature: WireSignature {
            params: vec![operand],
            returns: WireReturn::Answers(WireResults::single(result)),
        },
    });

    store
}

/// A program's rows of `/double: (Nat) -> Nat`.
fn doubling() -> ForeignStore {
    declaring("/double", WireType::Nat, WireType::Nat)
}

/// What linking `name` of `foreigns` answers, over `bindings` and a host that answers nothing.
fn linked(foreigns: &ForeignStore, bindings: &ForeignBindings, name: &str) -> Result<(), String> {
    link(
        &mut Linker::new(test_engine()),
        foreigns,
        &bindings.answers,
        &Answers::default(),
        &filer(),
        name,
    )
    .map_err(|stop| stop.to_string())
}

/// A host to file what an answer gives later with, which no link here calls.
fn filer() -> Arc<dyn HostOps + Send + Sync> {
    Arc::new(MockHost::builder().build().0)
}

#[test]
fn an_answer_that_crosses_as_its_row_is_linked() {
    let mut bindings = ForeignBindings::empty();
    bindings.define("/double", |x: u64| x * 2);

    linked(&doubling(), &bindings, "/double").expect("the answer crosses as the row");
}

#[test]
fn an_answer_whose_operands_cross_otherwise_is_refused() {
    let mut bindings = ForeignBindings::empty();
    bindings.define("/double", |x: i64| x.unsigned_abs() * 2);

    assert_eq!(
        linked(&doubling(), &bindings, "/double").unwrap_err(),
        "signature mismatch: a binding answers `/double`; obtained: (Int) -> (Nat); expected: (Nat) -> (Nat)"
    );
}

#[test]
fn an_answer_whose_results_cross_otherwise_is_refused() {
    let mut bindings = ForeignBindings::empty();
    bindings.define("/double", |x: u64| x.is_multiple_of(2));

    assert_eq!(
        linked(&doubling(), &bindings, "/double").unwrap_err(),
        "signature mismatch: a binding answers `/double`; obtained: (Nat) -> (Bool); expected: (Nat) -> (Nat)"
    );
}

#[test]
fn a_row_nothing_answers_is_refused_by_name() {
    assert_eq!(
        linked(&doubling(), &ForeignBindings::empty(), "/double").unwrap_err(),
        "no implementation: `/double` is declared `foreign`; no module answers it, and this host does not"
    );
}

/// Recording an answer refuses nothing, so what a binding gets wrong about the program is refused where a run admits its bindings: a row answered twice, and a name the program declares no row for.
#[test]
fn a_binding_the_program_cannot_use_is_refused_by_name() {
    let mut twice = ForeignBindings::empty();
    twice.define("/double", |x: u64| x * 2);
    twice.define("/double", |x: u64| x + x);

    assert_eq!(
        twice.answers.admit(&doubling()).unwrap_err().to_string(),
        "duplicate answer: `/double` is answered twice by the bindings of this run"
    );

    let mut stray = ForeignBindings::empty();
    stray.define("/double", |x: u64| x * 2);
    stray.define("/halve", |x: u64| x / 2);

    assert_eq!(
        stray.answers.admit(&doubling()).unwrap_err().to_string(),
        "unknown declaration: a binding answers `/halve`; the program declares no `foreign` of that name"
    );
}

/// A row that does not return is answered by an answer that does not either, one whose reply is a `Termination`. An answer that returns nothing is another row's: it would come back into a guest that holds no code for it.
#[test]
fn a_row_that_does_not_return_is_answered_by_a_termination() {
    let mut store = ForeignStore::new();
    store.register(ForeignFunction {
        name: "/abort".to_string(),
        signature: WireSignature {
            params: vec![WireType::Byte],
            returns: WireReturn::Never,
        },
    });

    let mut ending = ForeignBindings::empty();
    ending.define("/abort", Termination);
    linked(&store, &ending, "/abort").expect("the answer ends the program as the row does");

    let mut returning = ForeignBindings::empty();
    returning.define("/abort", |_: u8| ());

    assert_eq!(
        linked(&store, &returning, "/abort").unwrap_err(),
        "signature mismatch: a binding answers `/abort`; obtained: (Byte) -> (); expected: (Byte) -> Never"
    );
}

/// The rows a host answers, each as the table describes it.
fn host_foreigns() -> ForeignStore {
    let mut foreigns = ForeignStore::new();
    for op in HostOp::ALL {
        foreigns.register(ForeignFunction {
            name: op.declared(),
            signature: op.signature().clone(),
        });
    }

    foreigns
}

/// Every row of `foreigns`, which are the host's, linked by the host's own answers.
fn host_linked(foreigns: &ForeignStore) -> Linker<Guest> {
    let answers = host_rows(&filer());
    let mut linker = Linker::new(test_engine());
    for row in foreigns.iter() {
        link(
            &mut linker,
            foreigns,
            &Answers::default(),
            &answers,
            &filer(),
            row.name(),
        )
        .unwrap_or_else(|refusal| panic!("{refusal}"));
    }

    linker
}

/// Every answer the host gives is generated from its table row, and its binding states the row's wire signature: linking each against the declaration the table describes holds the shapes its operand and reply types state to that signature, for every row and not only the ones a program reaches. It calls none of them: what a value of each type crosses as is held where the types are (`raw::tests`).
#[test]
fn every_host_answer_crosses_as_its_row() {
    host_linked(&host_foreigns());
}

/// Each host answer is a function of the very type a program imports it at, whichever form defined it: a typed function's type is read off its own parameters and results, the lane's among them, and the row's off its declaration, and an import links to no function of another.
#[test]
fn every_host_answer_is_linked_at_its_imports_type() {
    let foreigns = host_foreigns();
    let linker = host_linked(&foreigns);
    let mut store = guest_store(test_engine(), GUEST_HEAP);

    for row in foreigns.iter() {
        let linked = linker
            .get(&mut store, Namespace::Ffi.as_str(), row.name())
            .expect("the row is linked")
            .into_func()
            .expect("a function")
            .ty(&store);
        let imported = host_func_type(test_engine(), row);

        assert!(
            FuncType::eq(&linked, &imported),
            "{}: {linked} for {imported}",
            row.name()
        );
    }
}

// The engine is built once, so a process that started it one way keeps it that way: a start with the same choice is answered as the first was, and one with the other is refused.
#[test]
fn a_start_with_the_other_choice_is_refused() {
    start_test_engine();

    assert!(start_engine(GuestMap::Unwritten).is_ok());
    assert!(start_engine(GuestMap::Written).is_err());
}

/// A recorder that hears every site and counts the spans it hears created.
#[derive(Clone, Default)]
struct Counting(Arc<AtomicU64>);

impl Recorder for Counting {
    fn hears(&self, _: Instrument) -> bool {
        true
    }

    fn created(&self, _: u64, _: Origin, _: Values<'_>) {
        self.0.fetch_add(1, Ordering::Relaxed);
    }

    fn recorded(&self, _: u64, _: Values<'_>) {}

    fn entered(&self, _: u64) {}

    fn exited(&self, _: u64) {}

    fn closed(&self, _: u64) {}

    fn sampled(&self, _: Origin, _: Values<'_>) {}
}

/// A thread that waits for a guest wakes when asked, for as long as the guest runs: once it has ended there is nobody to ask, and the asking returns.
#[test]
fn a_thread_that_waits_for_a_guest_wakes_when_asked() {
    let waiting = || {
        JOINING
            .lock()
            .expect("no thread panics while it holds who waits")
            .iter()
            .filter(|asks| asks.strong_count() > 0)
            .count()
    };

    on_guest_stack(|| {
        assert_eq!(waiting(), 1);
        wake_joining();
    })
    .expect("the guest's stack is built");

    assert_eq!(waiting(), 0);
    wake_joining();
}

/// A panic on the guest's thread reaches its caller as itself, and ends the caller's wait as a return does.
#[test]
#[should_panic(expected = "the guest's own")]
fn a_guests_panic_reaches_its_caller() {
    let _ = on_guest_stack::<()>(|| panic!("the guest's own"));
}

/// A recorder its caller set for its own thread alone is the one a module runs under on the thread built for it, so a measurement's phase and a test hear the module's host calls.
#[test]
fn a_module_runs_under_the_recorder_its_caller_set() {
    let counting = Counting::default();
    heard_by(counting.clone(), || {
        on_guest_stack(|| {
            profile!("on_the_guest_stack");
        })
    })
    .expect("the guest's stack is built");

    assert_eq!(counting.0.load(Ordering::Relaxed), 1);
}
