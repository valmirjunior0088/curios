//! Scalar replacement of structural tuples whose runtime-dependent type changes their width.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_cps::{FieldGroup, Intrinsic, Module, Node, NodeId, ValueExpr},
    curios_native::{ForeignBindings, test_support::*},
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::{Entrypoint, RootSource},
};

/// The loop toggles between two- and three-field tuples, reading their common first field under the matching `Bool` arm. Its host-read first field prevents literal-tag specialization from separating the widths before they merge. Scalar replacement removes the projections and the three-field construction; the result still follows the input on both widths and after several backedges.
#[test]
fn a_runtime_dependent_tuple_width_is_split_into_fields() {
    let source = r#"
        use /std/{Bool, Nat, List, Proc}
        def Shape(b: Bool) -> Type =>
            match b | true => {Nat, Nat} | false => {Nat, Nat, Nat} end;
        def make(b: Bool, n: Nat) -> Shape(b) =>
            match b
            | true => (n, 2)
            | false => (n, 4, 5)
            end;
        def loop(b: Bool, x: Shape(b), n: Nat, fuel: Nat) -> Nat =>
            match fuel
            | 0 => match b | true => x.0 | false => x.0 end
            | rest + 1 =>
                let next = Bool/not(b);
                loop(next, make(next, n + 1), n + 1, rest)
            end;
        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let b = Nat/eql(n, 1);
            /std/print(Nat/to_str(loop(b, make(b, n), n, n)));
        entry()
        "#;
    let entrypoint = source.parse::<Entrypoint>().unwrap();
    let mut captured = None;
    let (wasm, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                captured = Some(module.clone());
            }
        },
    )
    .expect("the runtime-dependent product compiles");
    let module = captured.expect("the pipeline observes cps-optm");
    let loop_cont = module
        .continuation_ids()
        .find(|&id| module.continuation(id).unwrap().debug_name.as_deref() == Some("/loop"))
        .expect("the recursive loop is contified");
    assert_eq!(
        module.field_groups().get(&loop_cont),
        Some(&vec![FieldGroup { start: 1, width: 1 }]),
        "the tuple parameter travels as its one live field"
    );

    // Owning links include a function's local continuations but exclude the functions it defines, which are the library's: their error handling legitimately reads structural tuples.
    let owned = |body: NodeId| {
        let mut pending = vec![body];
        let mut nodes = Vec::new();
        while let Some(id) = pending.pop() {
            let node = module.node(id).unwrap();
            match node {
                Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => {
                    pending.push(*next);
                }
                Node::LetFun { body, .. } => pending.push(*body),
                Node::LetCont {
                    continuations,
                    body,
                } => {
                    pending.push(*body);
                    pending.extend(
                        continuations
                            .iter()
                            .map(|&id| module.continuation(id).unwrap().body),
                    );
                }
                _ => {}
            }
            nodes.push(node);
        }
        nodes
    };
    // The function that owns the loop is the one that enters it, `make` inlined there; the entry's own chain is none of it, and reads the arguments off the record the host answers.
    let nodes = module
        .function_ids()
        .map(|id| owned(module.function(id).unwrap().body))
        .find(|nodes| {
            nodes.iter().any(|node| {
                matches!(
                    node,
                    Node::LetCont { continuations, .. } if continuations.contains(&loop_cont)
                )
            })
        })
        .expect("a function owns the loop");
    assert!(
        nodes.iter().all(|node| !matches!(
            node,
            Node::LetIntrinsic {
                op: Intrinsic::TupleGet(_),
                ..
            }
        )),
        "the loop and the function that enters it read fields directly: {module}"
    );
    assert!(
        nodes.iter().all(|node| !matches!(
            node,
            Node::LetValue { value: ValueExpr::Tuple(fields), .. } if fields.len() == 3
        )),
        "neither entering nor iterating the loop materializes the wider tuple: {module}"
    );

    let compiled = to_compiled(&wasm, foreigns).expect("the scalarized program compiles");
    for (args, expected) in [
        (&[][..], b"0".as_slice()),
        (&["argument"][..], b"2".as_slice()),
        (&["argument", "argument"][..], b"4".as_slice()),
    ] {
        let (system, io) = MockHost::builder().args(named(args)).build();
        assert_eq!(compiled.run(system, ForeignBindings::empty()), Ok(0));
        assert_eq!(io.output(), expected);
    }
}

/// An exit arm that builds a value nothing reads leaves the loop its window: the unread `0x[h, ..t]` goes as a total operation does, so no arm reads the suffix as a value and the loop carries `(base, end, length)` instead of cutting a view at every byte.
#[test]
fn an_unread_construction_in_an_exit_arm_leaves_the_loop_its_window() {
    let source = r#"
        use /std/{Nat, Bytes, List, Option, Proc}
        def walk(b: Bytes, k: Nat) -> Nat =>
            match b
            | 0x[] => k
            | 0x[h, ..t] =>
                match h == 46
                | true => let _ = 0x[h, ..t]; k
                | false => walk(t, k + 1)
                end
            end;
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let bytes = Option/unwrap_or(List/first(arguments), 0x[]);
            /std/print(Nat/to_str(walk(bytes, 0)));
        entry()
        "#;
    let entrypoint = source.parse::<Entrypoint>().unwrap();
    let mut captured = None;
    let (wasm, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                captured = Some(module.clone());
            }
        },
    )
    .expect("the walk compiles");
    let module = captured.expect("the pipeline observes cps-optm");
    let walk = module
        .continuation_ids()
        .find(|&id| module.continuation(id).unwrap().debug_name.as_deref() == Some("/walk"))
        .expect("the recursive walk is contified");
    assert_eq!(
        module.field_groups().get(&walk),
        Some(&vec![FieldGroup { start: 0, width: 3 }]),
        "the bytes travel as their window: {module}"
    );

    let compiled = to_compiled(&wasm, foreigns).expect("the walk compiles to a program");
    for (argument, expected) in [("abc", b"3".as_slice()), ("ab.c", b"2".as_slice())] {
        let (system, io) = MockHost::builder().args(named(&[argument])).build();
        assert_eq!(compiled.run(system, ForeignBindings::empty()), Ok(0));
        assert_eq!(io.output(), expected);
    }
}

/// A walk that hands its decoder a step is the loop its in-place spelling is. The decoder recurs on nothing and calls the step from two sites, each a tail call of the walk once the decoder is inlined, so the step is a continuation of the walk (`curios-cps/README.md`'s decision "A loop its caller defines is contified into it, wherever its step leads"), the walk the single-entry loop that makes of it, and its bytes travel as their window, no suffix built at a step.
#[test]
fn a_walk_through_a_step_its_decoder_calls_twice_keeps_its_window() {
    let source = r#"
        use /std/{Nat, Bytes, Byte, List, Option, Proc}
        def decode(@R: Type, b: Bytes, done: R, step: (Nat, Bytes) -> R) -> R =>
            match b
            | 0x[] => done
            | 0x[h, ..t] =>
                match Byte/to_nat(h) < 128
                | true => step(Byte/to_nat(h), t)
                | false =>
                    match t
                    | 0x[] => done
                    | 0x[c, ..t1] => step(Byte/to_nat(h) + Byte/to_nat(c), t1)
                    end
                end
            end;
        def sum(b: Bytes, acc: Nat) -> Nat =>
            decode(b, acc, (n, rest) => sum(rest, acc + n));
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let bytes = Option/unwrap_or(List/first(arguments), 0x[]);
            /std/print(Nat/to_str(sum(bytes, 0)));
        entry()
        "#;
    let entrypoint = source.parse::<Entrypoint>().unwrap();
    let mut captured = None;
    let (wasm, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                captured = Some(module.clone());
            }
        },
    )
    .expect("the walk compiles");
    let module = captured.expect("the pipeline observes cps-optm");
    let continuation = |name: &str| {
        module
            .continuation_ids()
            .find(|&id| module.continuation(id).unwrap().debug_name.as_deref() == Some(name))
    };
    let walk = continuation("/sum").expect("the walk is contified");
    assert!(
        continuation("/sum/1").is_some(),
        "the step is a continuation of the walk: {module}"
    );
    assert_eq!(
        module.field_groups().get(&walk),
        Some(&vec![FieldGroup { start: 0, width: 3 }]),
        "the bytes travel as their window: {module}"
    );

    let compiled = to_compiled(&wasm, foreigns).expect("the walk compiles to a program");
    for (argument, expected) in [("abc", b"294".as_slice()), ("a\u{e9}", b"461".as_slice())] {
        let (system, io) = MockHost::builder().args(named(&[argument])).build();
        assert_eq!(compiled.run(system, ForeignBindings::empty()), Ok(0));
        assert_eq!(io.output(), expected);
    }
}

/// A scanner written as a function a state is one loop, each state a continuation its text reaches as a window. `inside` and `quoted` go on in one another and are both entered from `outside`, so the loop they make has no one header.
#[test]
fn a_scanner_written_as_three_functions_is_one_loop() {
    let source = r#"
        use /std/{Nat, Bytes, Byte, List, Option, Proc}
        def outside(b: Bytes, n: Nat) -> Nat =>
            match b
            | 0x[] => n
            | 0x[h, ..t] =>
                match Byte/to_nat(h) | 32 => outside(t, n) | 34 => quoted(t, n + 1) | _ => inside(t, n + 1) end
            end;
        def inside(b: Bytes, n: Nat) -> Nat =>
            match b
            | 0x[] => n
            | 0x[h, ..t] =>
                match Byte/to_nat(h) | 32 => outside(t, n) | 34 => quoted(t, n) | _ => inside(t, n) end
            end;
        def quoted(b: Bytes, n: Nat) -> Nat =>
            match b
            | 0x[] => n
            | 0x[h, ..t] => match Byte/to_nat(h) | 34 => inside(t, n) | _ => quoted(t, n) end
            end;
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let bytes = Option/unwrap_or(List/first(arguments), 0x[]);
            /std/print(Nat/to_str(outside(bytes, 0)));
        entry()
        "#;
    is_one_loop(
        source,
        &["/outside", "/inside", "/quoted"],
        &[("", b"0"), ("ab  cd", b"2"), ("ab \"c d\" e\"f g\"h", b"3")],
    );
}

/// A scanner whose states add to what the next answers is the loop it is where each hands its count on: the count is an accumulator each state threads, and none keeps a call waiting.
#[test]
fn a_scanner_that_adds_to_what_the_next_state_answers_is_one_loop() {
    let source = r#"
        use /std/{Nat, Bytes, Byte, List, Option, Proc}
        def outside(b: Bytes) -> Nat =>
            match b
            | 0x[] => 0
            | 0x[h, ..t] => match Byte/to_nat(h) | 32 => outside(t) | _ => inside(t) + 1 end
            end;
        def inside(b: Bytes) -> Nat =>
            match b
            | 0x[] => 0
            | 0x[h, ..t] => match Byte/to_nat(h) | 32 => outside(t) | _ => inside(t) end
            end;
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let bytes = Option/unwrap_or(List/first(arguments), 0x[]);
            /std/print(Nat/to_str(outside(bytes)));
        entry()
        "#;
    is_one_loop(
        source,
        &["/outside@w", "/inside@w"],
        &[("", b"0"), ("ab  cd", b"2"), (" a b c ", b"3")],
    );
}

/// `source`, whose entry reads one argument, is one loop: each of `states` is one continuation its text reaches as a window, and each case prints what is expected of it.
fn is_one_loop(source: &str, states: &[&str], cases: &[(&str, &[u8])]) {
    let entrypoint = source.parse::<Entrypoint>().unwrap();
    let mut captured = None;
    let (wasm, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                captured = Some(module.clone());
            }
        },
    )
    .expect("the scanner compiles");
    let module = captured.expect("the pipeline observes cps-optm");
    for &state in states {
        assert_eq!(
            groups_of(&module, state),
            [Some(vec![FieldGroup { start: 0, width: 3 }])],
            "{state} is one continuation, its text a window: {module}"
        );
    }

    let compiled = to_compiled(&wasm, foreigns).expect("the scanner compiles to a program");
    for &(argument, expected) in cases {
        let (system, io) = MockHost::builder().args(named(&[argument])).build();
        assert_eq!(compiled.run(system, ForeignBindings::empty()), Ok(0));
        assert_eq!(io.output(), expected);
    }
}

/// Each continuation of `module` named `name`, with the field groups it travels in.
fn groups_of(module: &Module, name: &str) -> Vec<Option<Vec<FieldGroup>>> {
    module
        .continuation_ids()
        .filter(|&id| {
            module
                .continuation(id)
                .expect("a listed continuation is live")
                .debug_name
                .as_deref()
                == Some(name)
        })
        .map(|id| module.field_groups().get(&id).cloned())
        .collect()
}

/// A loop that counts down before it looks at its text, handed a text the program matched out of its arguments. The count's zero leaves the text unread and the text comes out of a slot, so neither what made it nor a read before any call says it is one; the match's result, whose type is `Bytes`, states it, and the loop travels its text as its window, no suffix built at a step.
#[test]
fn a_text_out_of_the_arguments_travels_as_its_window() {
    let source = r#"
        use /std/{Byte, Bytes, List, Nat, Option, Proc}
        def sum(n: Nat, b: Bytes, total: Nat) -> Nat =>
            match n
            | 0 => total
            | k + 1 => match b
                | 0x[] => total
                | 0x[x, ..rest] => sum(k, rest, total + Byte/to_nat(x))
                end
            end;
        def entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            let b = match List/first(args) | none() => 0x[] | some(a) => a end;
            /std/print(Nat/to_str(sum(List/length(args) + 3, b, 0)));
        entry()
        "#;

    let module = cps_optm_module(source);
    assert_eq!(
        groups_of(&module, "/sum"),
        [Some(vec![FieldGroup { start: 1, width: 3 }])],
        "the text travels as its window: {module}"
    );
    let raw = compiled_raw(source);
    assert_eq!(run_with(&raw, &["abc"]), b"294");
    assert_eq!(run_with(&raw, &["a\u{e9}"]), b"461");
    assert_eq!(run_with(&raw, &[]), b"0");
}

/// A step of a walk over a text cuts nothing where the program steps from two places and the step stays a call: it reads the text where it stands, as it does read in place in the walk's own loop.
#[test]
fn a_text_stepped_from_two_places_is_cut_at_neither() {
    let source = r#"
        use /std/{Nat, Str, Char, Show, print}
        use /std/Str/{At}
        def twice(s: Str, n: Nat) -> Str => match n | 0 => s | m + 1 => twice(Str/concat(s, s), m) end;
        def size(s: Str) -> Nat =>
            At/forward(
                (_: At(s)) => Nat,
                (p, again) =>
                    match At/try_next(s, p)
                    | none() => 0
                    | some(a) =>
                        match At/try_next(s, a.past)
                        | none() => 0
                        | some(b) => Char/to_nat(b.char)
                        end + again(a.past, a.progress)
                    end,
                At/start(s));
        print(Show/show(size(twice("abcdefghijklmnopqrstuvwxyz", 14))))
        "#;

    let module = cps_optm_module(source);
    let cuts = cps_operations(&module)
        .into_iter()
        .filter(|operation| operation == "BytesSlice" || operation == "BytesRest")
        .count();
    assert_eq!(cuts, 0, "{module}");
}

/// `/std/Str/At/floor` counts down before it looks at a byte, and its text is a parameter's, which the parameter's type states: the loop `Str/trim` reaches travels its text as its window.
#[test]
fn a_count_down_before_a_byte_travels_as_its_window() {
    let source = r#"
        use /std/{print, Nat, Str, Proc, List, Option}
        def program() -> /std/Io({}) =>
            let argument = Option/unwrap_or(List/first(Proc/args()!), 0x[]);
            print(Nat/to_str(Str/length(Str/trim(Str/of_bytes_lossy(argument)))));
        program()
        "#;

    let module = cps_optm_module(source);
    let floors = groups_of(&module, "/std/Str/At/floor");
    assert!(
        !floors.is_empty()
            && floors
                .iter()
                .all(|groups| groups == &Some(vec![FieldGroup { start: 0, width: 3 }])),
        "each copy of the loop travels its text as its window: {module}"
    );
    let raw = compiled_raw(source);
    assert_eq!(run_with(&raw, &["  ab  "]), b"2");
    assert_eq!(run_with(&raw, &[""]), b"0");
}

/// A loop over a family that travels as its fields, testing the tag before it takes the text apart. The slot holds no text where the family's other constructor built the value, so a length read above the loop's entry stops the program before its first turn. The third family's other constructor writes nothing there, which explication pads with a filler.
#[test]
fn a_slot_is_read_as_a_text_only_under_its_tag() {
    let option = r#"
        use /std/{print, Nat, List, Option, Str, Io, Proc}
        def weigh(lines: List(Str), mode: Option(Str), total: Nat) -> Nat =>
            match lines
            | [] => total
            | [line, ..rest] =>
                match mode
                | some("long") => weigh(rest, mode, total + Str/length(line))
                | _ => weigh(rest, mode, total + 1)
                end
            end;
        def program() -> Io({}) =>
            let mode: Option(Str) =
                match Proc/args()!
                | [first, ..rest] => Option/some(Str/of_bytes_lossy(first))
                | [] => Option/none()
                end;
            print(Nat/to_str(weigh(["one", "three"], mode, 0)));
        program()
        "#;
    let sequence = r#"
        use /std/{print, Nat, List, Option, Io, Proc}
        def weigh(n: Nat, mode: Option(List(Nat)), total: Nat) -> Nat =>
            match n
            | 0 => total
            | k + 1 =>
                match mode
                | some([3]) => weigh(k, mode, total + 5)
                | _ => weigh(k, mode, total + 1)
                end
            end;
        def program() -> Io({}) =>
            let mode: Option(List(Nat)) =
                match Proc/args()!
                | [_, ..rest] => Option/some([List/length(rest)])
                | [] => Option/none()
                end;
            print(Nat/to_str(weigh(2, mode, 0)));
        program()
        "#;
    let padded = r#"
        use /std/{print, Byte, Bytes, Nat, Io, Proc}
        induct Mode: Type | quiet() | loud(text: Bytes) end
        def walk(n: Nat, mode: Mode, total: Nat) -> Nat =>
            match n
            | 0 => total
            | k + 1 =>
                match mode
                | loud(0x[x, ..rest]) => walk(k, Mode/loud(rest), total + Byte/to_nat(x))
                | _ => walk(k, mode, total + 1)
                end
            end;
        def program() -> Io({}) =>
            let mode: Mode =
                match Proc/args()!
                | [first, ..rest] => Mode/loud(first)
                | [] => Mode/quiet()
                end;
            print(Nat/to_str(walk(3, mode, 0)));
        program()
        "#;

    let [option, sequence, padded] = [option, sequence, padded].map(compiled_raw);
    assert_eq!(run_with(&option, &[]), b"2");
    assert_eq!(run_with(&option, &["long"]), b"8");
    assert_eq!(run_with(&option, &["short"]), b"2");
    assert_eq!(run_with(&sequence, &[]), b"2");
    assert_eq!(run_with(&sequence, &["a", "b", "c", "d"]), b"10");
    assert_eq!(run_with(&padded, &[]), b"3");
    assert_eq!(run_with(&padded, &["ab"]), b"196");
}

/// No slot here is left unwritten: the two constructors share one, a text's beside a number's, and a number past an i31 is boxed, so its length as a text is asked of a value of another kind.
#[test]
fn a_slot_two_constructors_share_is_read_as_the_one_its_tag_names() {
    let source = r#"
        use /std/{Nat, List, Option, Str, Io, Proc}
        induct Event: Type
        | moved(Nat, Nat)
        | typed(Str, Nat)
        end
        def replay(times: Nat, event: Event, total: Nat) -> Nat =>
            match times
            | 0 => total
            | k + 1 =>
                match event
                | moved(_, by) => replay(k, event, total + by)
                | typed("q", _) => replay(k, event, total)
                | typed(_, by) => replay(k, Event/moved((by + k) * 4000000000000, by), total + by)
                end
            end;
        def read(y: Nat) -> Event =>
            match y % 2
            | 0 => Event/moved((y + 1) * 4000000000000, 10)
            | _ => Event/typed(Nat/to_str(y), 1)
            end;
        def top(n: Nat, y: Nat) -> Nat => replay(n, read(y), 0) * 1000 + replay(y, read(n), 0);
        def number(text: /std/Bytes) -> Nat => Option/unwrap_or(Nat/try_of_str(Str/of_bytes_lossy(text)), 0);
        def program() -> Io({}) =>
            match Proc/args()!
            | [a, b, ..rest] => /std/print(Nat/to_str(top(number(a), number(b))))
            | _ => Io/pure(())
            end;
        program()
        "#;

    let raw = compiled_raw(source);
    for (arguments, answer) in [
        (["0", "0"], "0"),
        (["1", "0"], "10000"),
        (["1", "1"], "1001"),
        (["1", "2"], "10002"),
        (["2", "1"], "2010"),
    ] {
        assert_eq!(
            run_with(&raw, &arguments),
            answer.as_bytes(),
            "{arguments:?}"
        );
    }
}

/// No family stands here at all: what the loop carries has a type a `Bool` decides, so the arm that takes it apart as bytes says nothing of what travels under the other, which hands it on unread.
#[test]
fn a_value_whose_type_another_decides_is_taken_apart_only_where_it_is_read() {
    let program = |other: &str, made: &str| {
        fill!(
            r#"
        use /std/{Bool, Byte, Bytes, List, Nat, Proc}

        def Held(b: Bool) -> Type => match b | true => Bytes | false => ${other} end;

        def walk(k: Nat, b: Bool, x: Held(b), total: Nat) -> Nat =>
            match k
            | 0 => total
            | m + 1 =>
                match b
                | true =>
                    match x
                    | 0x[] => total
                    | 0x[h, ..t] => walk(m, true, t, total + Byte/to_nat(h))
                    end
                | false => walk(m, false, x, total + 1)
                end
            end;

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let total = walk(n + 3, n == 1, match n == 1 | true => 0x[1, 2, 3] | false => ${made} end, 0);
            /std/print(Nat/to_str(total));
        entry()
        "#,
            other,
            made
        )
    };

    for (other, made) in [
        ("List(Nat)", "[n, 7]"),
        ("Nat", "n + 100000000000000000000000"),
    ] {
        let source = program(other, made);
        let raw = compiled_raw(&source);
        assert_eq!(run_with(&raw, &[]), b"3", "{other}");
        assert_eq!(run_with(&raw, &["one"]), b"6", "{other}");
    }
}

/// A text a join carries inside a product is the text every edge into the join hands, so the loop travels it as its window, as it does a text a match binds: a structure's field, a record's, a pair's and the payload of a family of one constructor alike.
#[test]
fn a_text_a_join_carries_in_a_product_travels_as_its_window() {
    let program = |declared: &str, kind: &str, some: &str, none: &str, read: &str| {
        fill!(
            r#"
        use /std/{Byte, Bytes, List, Nat, Proc}
        ${declared}
        def sum(n: Nat, b: Bytes, total: Nat) -> Nat =>
            match n
            | 0 => total
            | k + 1 => match b
                | 0x[] => total
                | 0x[x, ..rest] => sum(k, rest, total + Byte/to_nat(x))
                end
            end;
        def entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            let r: ${kind} = match args | [a, ..rest] => ${some} | [] => ${none} end;
            /std/print(Nat/to_str(${read}));
        entry()
        "#,
            declared,
            kind,
            some,
            none,
            read
        )
    };

    for (declared, kind, some, none, read) in [
        (
            "struct Held: Type { text: Bytes, extra: Nat }",
            "Held",
            "Held { text = a, extra = List/length(rest) }",
            "Held { text = 0x[], extra = 0 }",
            "sum(List/length(args) + 3, r.text, 0)",
        ),
        (
            "",
            "{text: Bytes, extra: Nat}",
            "(text = a, extra = List/length(rest))",
            "(text = 0x[], extra = 0)",
            "sum(List/length(args) + 3, r.text, 0)",
        ),
        (
            "",
            "{Bytes, Nat}",
            "(a, List/length(rest))",
            "(0x[], 0)",
            "sum(List/length(args) + 3, r.0, 0)",
        ),
        (
            "induct Wrap: Type | wrap(text: Bytes, extra: Nat) end",
            "Wrap",
            "Wrap/wrap(a, List/length(rest))",
            "Wrap/wrap(0x[], 0)",
            "match r | wrap(text, _) => sum(List/length(args) + 3, text, 0) end",
        ),
    ] {
        let source = program(declared, kind, some, none, read);
        let module = cps_optm_module(&source);
        assert_eq!(
            groups_of(&module, "/sum"),
            [Some(vec![FieldGroup { start: 1, width: 3 }])],
            "{kind}: the text travels as its window: {module}"
        );
        let raw = compiled_raw(&source);
        assert_eq!(run_with(&raw, &["abc"]), b"294", "{kind}");
        assert_eq!(run_with(&raw, &["a\u{e9}"]), b"461", "{kind}");
        assert_eq!(run_with(&raw, &[]), b"0", "{kind}");
    }
}

/// The fields `a0` to `a{width - 1}` of a state, each written as `one` writes it, joined by `between`.
fn each_field(width: usize, between: &str, one: impl Fn(usize) -> String) -> String {
    (0..width).map(one).collect::<Vec<_>>().join(between)
}

/// A loop's state travels as its fields however many it has: jumps alone carry it, and nothing is built at a turn.
#[test]
fn a_loop_of_jumps_carries_a_state_of_any_width_as_its_fields() {
    for (width, printed) in [(15, "150"), (16, "168"), (40, "900")] {
        let source = fill!(
            r#"
            use /std/{Nat, List, Proc}
            struct State: Type { ${fields} }
            def turn(n: Nat, s: State) -> Nat =>
                match n
                | 0 => ${sum}
                | k + 1 => turn(k, State { ${moved} })
                end;
            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                /std/print(Nat/to_str(turn(n + 3, State { ${first} })));
            entry()
            "#,
            fields = each_field(width, ", ", |at| format!("a{at}: Nat")),
            sum = each_field(width, " + ", |at| format!("s.a{at}")),
            moved = each_field(width, ", ", |at| {
                format!("a{at} = s.a{} + 1", (at + 1) % width)
            }),
            first = each_field(width, ", ", |at| format!("a{at} = n + {at}")),
        );

        let module = cps_optm_module(&source);
        assert_eq!(
            groups_of(&module, "/turn"),
            [Some(vec![FieldGroup { start: 1, width }])],
            "the state of {width} fields travels as them: {module}"
        );
        assert_eq!(run_with(&compiled_raw(&source), &[]), printed.as_bytes());
    }
}

/// A state the loop hands to a call travels as its fields only where the call takes no more than one may be handed: past that the call takes it whole, so a loop that took it apart would build it again for each.
#[test]
fn a_state_handed_to_a_call_travels_whole_past_what_a_call_is_handed() {
    for (width, groups) in [
        (
            12,
            Some(vec![FieldGroup {
                start: 1,
                width: 12,
            }]),
        ),
        (20, None),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, List, Proc}
            struct State: Type { ${fields} }
            def weigh(s: State, k: Nat) -> Nat => ${weighed};
            def turn(n: Nat, s: State, acc: Nat) -> Nat =>
                match n
                | 0 => acc
                | k + 1 =>
                    match k % 2
                    | 0 => turn(k, s, acc + weigh(s, k))
                    | _ => turn(k, State { ${moved} }, weigh(s, acc % 100))
                    end
                end;
            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                /std/print(Nat/to_str(turn(n + 3, State { ${first} }, 0)));
            entry()
            "#,
            fields = each_field(width, ", ", |at| format!("a{at}: Nat")),
            weighed = each_field(width, " + ", |at| format!("k * s.a{at}")),
            moved = each_field(width, ", ", |at| format!("a{at} = s.a{}", (at + 1) % width)),
            first = each_field(width, ", ", |at| format!("a{at} = n + {at}")),
        );

        let module = cps_optm_module(&source);
        assert_eq!(
            groups_of(&module, "/turn"),
            [groups],
            "the state of {width} fields: {module}"
        );
    }
}
