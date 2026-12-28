//! What a recursive function's summary says about divergence, and what decides it.

use {
    super::FOLLOWED,
    crate::{test_support::*, *},
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    curios_tracing::{Instrument, Origin, Reading, Recorder, Values, heard_by},
    std::{
        collections::BTreeSet,
        rc::Rc,
        sync::{
            Arc,
            atomic::{AtomicU64, Ordering},
        },
    },
};

/// `fn loop(n) = loop(n)` — a self-call, so its component is recursive whatever it does. With `effectful`, a host call sits in the body beside it.
fn a_self_recursive_function(total: bool) -> Module {
    a_self_recursive_function_that(total, false)
}

/// Call the host in the innermost open block.
fn call_the_host(builder: &mut Builder) {
    let row = Arc::new(ForeignFunction {
        name: "/beep".into(),
        signature: WireSignature {
            params: vec![],
            returns: WireReturn::Answers(WireResults::single(WireType::Nat)),
        },
    });
    let foreign = builder.foreign(row);
    // A first call's lane: no token, and not dropped (`curios_abi::LANE_IN`).
    let none = builder.let_value(
        None,
        Rhs::Sequence {
            operation: SequenceOp::ListBuild,
            operands: vec![],
        },
    );
    let asking = builder.constant(Constant::Bool(false));
    builder.let_value(
        None,
        Rhs::Foreign {
            foreign,
            operands: vec![Atom::Value(none), Atom::Constant(asking)],
        },
    );
}

fn a_self_recursive_function_that(total: bool, effectful: bool) -> Module {
    let mut builder = Builder::new();
    let id = builder.reserve_function();
    let param = builder.value(Some("n".into()));
    builder.open_block();
    if effectful {
        call_the_host(&mut builder);
    }
    let call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(id),
            arguments: vec![Atom::Value(param)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(call)));
    builder.define_function(id, Some("loop".into()), vec![param], body);

    builder.open_block();
    builder.let_functions(vec![id]);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(id)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    if total {
        module.mark_total(id);
    }

    module
}

fn may_diverge(module: &Module) -> bool {
    let summary = Summary::analyze(module, &Analysis::analyze(module));
    let id = module
        .function_ids()
        .next()
        .expect("the fixture defines one function");
    summary
        .rhs_behavior(
            module,
            &Rhs::Apply {
                callee: Atom::Function(id),
                arguments: vec![],
            },
        )
        .observable
        .may_diverge
}

/// Recursion is what makes this stage unable to tell termination, and the carried verdict is what spares it from having to: the same function, seeded divergent without the verdict and pure with it.
///
/// The pair is the point. Reading the verdict is only sound because nothing here derives it — it is the size-change engine's, decided above Core, and already load-bearing for what erasure may delete.
#[test]
fn a_recursive_function_diverges_unless_its_definition_was_proved_total() {
    assert!(
        may_diverge(&a_self_recursive_function(false)),
        "a recursive function with no verdict must be assumed divergent",
    );
    assert!(
        !may_diverge(&a_self_recursive_function(true)),
        "a recursive function whose definition was proved total is not divergent",
    );
}

/// What the erased stage claims of a call nothing reads is the *conjunction*.
///
/// CPS has no lattice and no notion of purity: termination arrived from above Core, effects are this stage's summary, and both are in hand exactly once — here, for explication to carry. A function proved total but performing an effect is not droppable, which is the half a test of the verdict alone would miss.
#[test]
fn only_a_total_and_effect_free_function_is_droppable() {
    for (label, total, effectful, expected) in [
        ("total and pure", true, false, true),
        ("pure but unproved", false, false, false),
        ("total but performing", true, true, false),
    ] {
        let source = a_self_recursive_function_that(total, effectful);
        let droppable = droppable_functions(&source)
            .values()
            .any(|given| given.as_ref().is_some_and(BTreeSet::is_empty));
        assert_eq!(droppable, expected, "{label}");
    }
}

/// A call through a field of a product the module constructs is a call to what the construction holds — the shape a concept method's call erases to, the method projected off its witness and applied, which would otherwise be an unknown callee, taken to do anything. A projection off a product the walk cannot see constructed stays unknown.
#[test]
fn a_call_through_a_constructed_products_field_is_judged_as_that_field() {
    let mut builder = Builder::new();
    let schema = builder.product(ProductSchema {
        debug_name: Some("Dict".into()),
        fields: ProductFields::Declared(vec![named_opaque("method")]),
    });

    // fn method() = method
    let method = builder.reserve_function();
    builder.open_block();
    let method_body = builder.seal_block(Terminator::Return(Atom::Function(method)));
    builder.define_function(method, Some("method".into()), vec![], method_body);

    // fn through(dict) = dict.method()
    let through = builder.reserve_function();
    let parameter = builder.value(Some("dict".into()));
    builder.open_block();
    let opaque = builder.let_value(
        None,
        Rhs::Project {
            schema,
            product: Atom::Value(parameter),
            field: 0,
        },
    );
    let opaque_call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(opaque),
            arguments: vec![],
        },
    );
    let through_body = builder.seal_block(Terminator::Return(Atom::Value(opaque_call)));
    builder.define_function(
        through,
        Some("through".into()),
        vec![parameter],
        through_body,
    );

    // let dict = Dict { method }; let alias = dict; let known = alias.method; known()
    builder.open_block();
    builder.let_functions(vec![method, through]);
    let dict = builder.let_value(
        None,
        Rhs::Product {
            schema,
            fields: vec![Atom::Function(method)],
        },
    );
    let alias = builder.let_value(None, Rhs::Alias(Atom::Value(dict)));
    let known = builder.let_value(
        None,
        Rhs::Project {
            schema,
            product: Atom::Value(alias),
            field: 0,
        },
    );
    let known_call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(known),
            arguments: vec![],
        },
    );
    let entry = builder.seal_block(Terminator::Return(Atom::Value(known_call)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    // It returns itself, which makes its component recursive; the verdict is what says it returns.
    module.mark_total(method);

    let summary = Summary::analyze(&module, &Analysis::analyze(&module));
    let call = |callee| Rhs::Apply {
        callee: Atom::Value(callee),
        arguments: vec![],
    };
    assert_eq!(
        summary.rhs_behavior(&module, &call(known)),
        LocalBehavior::pure(),
        "a field of a constructed product is the function it holds",
    );
    assert_eq!(
        summary.rhs_behavior(&module, &call(opaque)),
        LocalBehavior::unknown(),
        "a field of a parameter is whatever the caller passes",
    );
}

/// `apply(f, x) = f(x)`, proved total, and `pick(g, x) = let h = g(x); h(x)`, applying a value it computed.
fn applying() -> (Module, FunctionId, ValueId, FunctionId) {
    let mut builder = Builder::new();
    let apply = builder.reserve_function();
    let f = builder.value(Some("f".into()));
    let x = builder.value(Some("x".into()));
    builder.open_block();
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(f),
            arguments: vec![Atom::Value(x)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.define_function(apply, Some("apply".into()), vec![f, x], body);

    let pick = builder.reserve_function();
    let g = builder.value(Some("g".into()));
    let y = builder.value(Some("y".into()));
    builder.open_block();
    let computed = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(g),
            arguments: vec![Atom::Value(y)],
        },
    );
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(computed),
            arguments: vec![Atom::Value(y)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.define_function(pick, Some("pick".into()), vec![g, y], body);

    builder.open_block();
    builder.let_functions(vec![apply, pick]);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(apply)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    module.mark_total(apply);
    module.mark_total(pick);
    (module, apply, f, pick)
}

/// A function applying a parameter does what the call hands it, so it crosses as droppable given that parameter rather than as an unknown; one applying a value it computed applies what nothing here can name, and crosses as never droppable.
#[test]
fn a_function_applying_its_parameter_is_droppable_given_it() {
    let (module, apply, f, pick) = applying();
    let droppable = droppable_functions(&module);
    assert_eq!(
        droppable[&apply],
        Some(BTreeSet::from([f])),
        "droppable given the function it applies"
    );
    assert_eq!(droppable[&pick], None, "a computed callee is an unknown");
}

/// The module `builder` ends with `functions` and an entry answering `asked`, one of them.
fn ended(mut builder: Builder, asked: FunctionId, functions: Vec<FunctionId>) -> Module {
    builder.open_block();
    builder.let_functions(functions);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(asked)));
    builder.set_entry(entry);
    builder.finalize().expect("the fixture verifies")
}

/// What is claimed of `asked`, one of the `functions` of a module `builder` ends with them, every function of it proved total.
fn claimed_of(
    builder: Builder,
    asked: FunctionId,
    functions: Vec<FunctionId>,
) -> Option<BTreeSet<ValueId>> {
    let mut module = ended(builder, asked, functions);
    for id in module.function_ids().collect::<Vec<_>>() {
        module.mark_total(id);
    }
    droppable_functions(&module)
        .remove(&asked)
        .expect("the function asked of is live")
}

/// What a walk hands its step to go on by.
#[derive(Debug, Clone, Copy)]
enum Onward {
    /// A closure that walks on with the same step.
    Walk,
    /// A closure that calls the host.
    Host,
    /// A value the walk computed.
    Computed,
}

/// `descend(step, s)`, which applies `step` to `s` and to each of `onward` in turn, `walk(n) = through(step, n)` and `through(step, s) = descend(step, s)`, every one proved total: the shape of `/std/Nat/descend`. The step applies what it goes on by where it `recurs`. Answers what is claimed of `walk`.
fn claimed_of_a_walk(onward: &[Onward], recurs: bool) -> Option<BTreeSet<ValueId>> {
    let mut builder = Builder::new();
    let descend = builder.reserve_function();
    let [step, s] = ["step", "s"].map(|name| builder.value(Some(name.into())));
    let mut answer = Atom::Value(s);
    builder.open_block();
    for on in onward {
        let walked = |state| Rhs::Apply {
            callee: Atom::Function(descend),
            arguments: vec![Atom::Value(step), Atom::Value(state)],
        };
        let handed = match on {
            Onward::Walk | Onward::Host => {
                let again = builder.reserve_function();
                let state = builder.value(Some("t".into()));
                builder.open_block();
                let answer = match on {
                    Onward::Host => {
                        call_the_host(&mut builder);
                        state
                    }
                    _ => builder.let_value(None, walked(state)),
                };
                let body = builder.seal_block(Terminator::Return(Atom::Value(answer)));
                builder.define_function(again, Some("again".into()), vec![state], body);
                builder.let_functions(vec![again]);
                Atom::Function(again)
            }
            Onward::Computed => Atom::Value(builder.let_value(None, walked(s))),
        };
        answer = Atom::Value(builder.let_value(
            None,
            Rhs::Apply {
                callee: Atom::Value(step),
                arguments: vec![Atom::Value(s), handed],
            },
        ));
    }
    let body = builder.seal_block(Terminator::Return(answer));
    builder.define_function(descend, Some("descend".into()), vec![step, s], body);

    let through = builder.reserve_function();
    let [handed, start] = ["handed", "start"].map(|name| builder.value(Some(name.into())));
    builder.open_block();
    let walked = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(descend),
            arguments: vec![Atom::Value(handed), Atom::Value(start)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(walked)));
    builder.define_function(through, Some("through".into()), vec![handed, start], body);

    let stepping = builder.reserve_function();
    let [m, again] = ["m", "again"].map(|name| builder.value(Some(name.into())));
    builder.open_block();
    let stepped = match recurs {
        true => builder.let_value(
            None,
            Rhs::Apply {
                callee: Atom::Value(again),
                arguments: vec![Atom::Value(m)],
            },
        ),
        false => m,
    };
    let body = builder.seal_block(Terminator::Return(Atom::Value(stepped)));
    builder.define_function(stepping, Some("stepping".into()), vec![m, again], body);

    let walk = builder.reserve_function();
    let n = builder.value(Some("n".into()));
    builder.open_block();
    let walked = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(through),
            arguments: vec![Atom::Function(stepping), Atom::Value(n)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(walked)));
    builder.define_function(walk, Some("walk".into()), vec![n], body);

    claimed_of(builder, walk, vec![descend, through, stepping, walk])
}

/// A step that goes on by what its walk hands it does what that does: a walk handing it the walk itself is droppable, however many functions hand the step on, and one place handing it more, or something the walk computed, keeps every call.
#[test]
fn a_walk_is_droppable_where_what_it_hands_its_step_is() {
    for (onward, recurs, expected) in [
        (vec![Onward::Walk], true, true),
        (vec![Onward::Walk, Onward::Walk], true, true),
        (vec![Onward::Host], true, false),
        (vec![Onward::Walk, Onward::Host], true, false),
        (vec![Onward::Host, Onward::Walk], true, false),
        (vec![Onward::Computed], true, false),
        (vec![Onward::Host], false, true),
    ] {
        let claimed = claimed_of_a_walk(&onward, recurs);
        let always = claimed.as_ref().is_some_and(BTreeSet::is_empty);
        assert_eq!(
            always, expected,
            "{onward:?}, recurs: {recurs}, {claimed:?}"
        );
    }
}

/// A function of `parameters` that answers what `body` builds of its own identity.
fn defined(
    builder: &mut Builder,
    name: &str,
    parameters: Vec<ValueId>,
    body: impl FnOnce(&mut Builder, FunctionId) -> Atom,
) -> FunctionId {
    let id = builder.reserve_function();
    builder.open_block();
    let answer = body(builder, id);
    let body = builder.seal_block(Terminator::Return(answer));
    builder.define_function(id, Some(name.into()), parameters, body);
    id
}

/// What `callee` answers `arguments`, computed in the innermost open block.
fn applied(builder: &mut Builder, callee: Atom, arguments: Vec<Atom>) -> Atom {
    Atom::Value(builder.let_value(None, Rhs::Apply { callee, arguments }))
}

/// `acting(y) = y`, which calls the host first where it `acts`.
fn acting(builder: &mut Builder, acts: bool) -> FunctionId {
    let y = builder.value(Some("y".into()));
    defined(builder, "acting", vec![y], |builder, _| {
        if acts {
            call_the_host(builder);
        }
        Atom::Value(y)
    })
}

/// `taking(h)`, which applies `h` where it `applies` what it is handed, and answers it otherwise.
fn taking(builder: &mut Builder, applies: bool) -> FunctionId {
    let h = builder.value(Some("h".into()));
    defined(builder, "taking", vec![h], |builder, _| match applies {
        true => applied(builder, Atom::Value(h), vec![Atom::Value(h)]),
        false => Atom::Value(h),
    })
}

/// A closure handed to two values, and to one of them beside another that does the same, is one node at every place that holds it: what is found of it is found once, however many values are handed it.
#[test]
fn what_an_argument_does_is_held_once_however_many_values_are_handed_it() {
    let mut builder = Builder::new();
    let [p, q, r, x, y, n] =
        ["p", "q", "r", "x", "y", "n"].map(|name| builder.value(Some(name.into())));
    let handing = defined(&mut builder, "handing", vec![p, q, r, n], |builder, _| {
        let [one, other] = [x, y].map(|parameter| {
            defined(builder, "applying", vec![parameter], |builder, _| {
                applied(builder, Atom::Value(r), vec![Atom::Value(parameter)])
            })
        });
        builder.let_functions(vec![one, other]);
        applied(builder, Atom::Value(p), vec![Atom::Function(one)]);
        let both = vec![Atom::Function(one), Atom::Function(other)];
        applied(builder, Atom::Value(q), both)
    });
    builder.open_block();
    builder.let_functions(vec![handing]);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(handing)));
    builder.set_entry(entry);
    let module = builder.finalize().expect("the fixture verifies");

    let summary = Summary::analyze(&module, &Analysis::analyze(&module));
    let found = &summary.functions[&handing].handing;
    let nodes = [&found[&p][0], &found[&q][0], &found[&q][1]];
    assert_eq!(nodes[0].applied, BTreeSet::from([r]), "each applies `r`");
    for node in nodes {
        assert!(Rc::ptr_eq(node, nodes[0]), "one node, not three alike");
    }
}

/// `carrying(p, q) = p((x) => q(x))` applies `q` by handing `p` a closure that does, so a call of it does what `q` does where `p` applies what it is handed, and only there.
#[test]
fn a_function_a_handed_closure_applies_counts_where_the_closure_is_applied() {
    for (applies, acts, expected) in [
        (true, true, false),
        (false, true, true),
        (true, false, true),
    ] {
        let mut builder = Builder::new();
        let acting = acting(&mut builder, acts);
        let taking = taking(&mut builder, applies);
        let [p, q, x, n] = ["p", "q", "x", "n"].map(|name| builder.value(Some(name.into())));
        let carrying = defined(&mut builder, "carrying", vec![p, q], |builder, _| {
            let carried = defined(builder, "carried", vec![x], |builder, _| {
                applied(builder, Atom::Value(q), vec![Atom::Value(x)])
            });
            builder.let_functions(vec![carried]);
            applied(builder, Atom::Value(p), vec![Atom::Function(carried)])
        });
        let calling = defined(&mut builder, "calling", vec![n], |builder, _| {
            let arguments = vec![Atom::Function(taking), Atom::Function(acting)];
            applied(builder, Atom::Function(carrying), arguments)
        });

        let claimed = claimed_of(builder, calling, vec![acting, taking, carrying, calling]);
        let always = claimed.as_ref().is_some_and(BTreeSet::is_empty);
        assert_eq!(always, expected, "applies: {applies}, acts: {acts}");
    }
}

/// `circling(p)` applies `p` to a closure that does nothing and calls itself with `(x) => p(acting)`. The `p` that closure captured and the `p` the call binds to the closure are one name for two values, and what `acting` does reaches the outer one through the closure alone.
#[test]
fn a_capture_of_a_handed_closure_is_not_the_parameter_it_stands_for() {
    for (acts, expected) in [(true, false), (false, true)] {
        let mut builder = Builder::new();
        let acting = acting(&mut builder, acts);
        let taking = taking(&mut builder, true);
        let [p, x, z, n] = ["p", "x", "z", "n"].map(|name| builder.value(Some(name.into())));
        let calm = defined(&mut builder, "calm", vec![z], |_, _| Atom::Value(z));
        let circling = defined(&mut builder, "circling", vec![p], |builder, circling| {
            applied(builder, Atom::Value(p), vec![Atom::Function(calm)]);
            let around = defined(builder, "around", vec![x], |builder, _| {
                applied(builder, Atom::Value(p), vec![Atom::Function(acting)])
            });
            builder.let_functions(vec![around]);
            applied(
                builder,
                Atom::Function(circling),
                vec![Atom::Function(around)],
            )
        });
        let calling = defined(&mut builder, "calling", vec![n], |builder, _| {
            applied(
                builder,
                Atom::Function(circling),
                vec![Atom::Function(taking)],
            )
        });

        let functions = vec![acting, taking, calm, circling, calling];
        let claimed = claimed_of(builder, calling, functions);
        let always = claimed.as_ref().is_some_and(BTreeSet::is_empty);
        assert_eq!(always, expected, "acts: {acts}");
    }
}

/// A recorder that keeps how much the analyses it hears followed.
#[derive(Clone, Default)]
struct Following(Arc<AtomicU64>);

impl Recorder for Following {
    fn hears(&self, instrument: Instrument) -> bool {
        instrument == Instrument::Sample
    }

    fn created(&self, _: u64, _: Origin, _: Values<'_>) {}

    fn recorded(&self, _: u64, _: Values<'_>) {}

    fn entered(&self, _: u64) {}

    fn exited(&self, _: u64) {}

    fn closed(&self, _: u64) {}

    fn sampled(&self, origin: Origin, values: Values<'_>) {
        for value in values.read().values {
            if let (FOLLOWED, Reading::Unsigned(followed)) = (origin.name, value.reading) {
                self.0.fetch_add(followed, Ordering::Relaxed);
            }
        }
    }
}

/// `size` functions, each handing the function it is handed on to the one before it, the first applying it.
fn a_chain(size: usize) -> Module {
    let mut builder = Builder::new();
    let mut chain = Vec::<FunctionId>::new();
    for _ in 0..size {
        let [k, x] = ["k", "x"].map(|name| builder.value(Some(name.into())));
        let before = chain.last().copied();
        chain.push(defined(
            &mut builder,
            "link",
            vec![k, x],
            |builder, _| match before {
                Some(before) => {
                    let arguments = vec![Atom::Value(k), Atom::Value(x)];
                    applied(builder, Atom::Function(before), arguments)
                }
                None => applied(builder, Atom::Value(k), vec![Atom::Value(x)]),
            },
        ));
    }
    let last = chain[size - 1];
    ended(builder, last, chain)
}

/// A function that hands each of `size` functions the same `size` closures, each applying `size` more it captures, called through another: its text grows with the square of `size`.
fn a_web(size: usize) -> Module {
    let mut builder = Builder::new();
    let values = |builder: &mut Builder, name: &str| {
        (0..size)
            .map(|_| builder.value(Some(name.into())))
            .collect::<Vec<_>>()
    };
    let apply_each = |builder: &mut Builder, functions: &[ValueId], arguments: &[Atom]| {
        for &function in functions {
            applied(builder, Atom::Value(function), arguments.to_vec());
        }
    };
    let atoms = |values: &[ValueId]| values.iter().copied().map(Atom::Value).collect::<Vec<_>>();

    let (takers, held) = (values(&mut builder, "taker"), values(&mut builder, "held"));
    let parameters = [takers.clone(), held.clone()].concat();
    let hand = defined(&mut builder, "hand", parameters, |builder, _| {
        let closures = values(builder, "x").into_iter().map(|x| {
            defined(builder, "closure", vec![x], |builder, _| {
                apply_each(builder, &held, &[Atom::Value(x)]);
                Atom::Value(x)
            })
        });
        let closures = closures.collect::<Vec<_>>();
        builder.let_functions(closures.clone());
        let handed = closures.into_iter().map(Atom::Function);
        apply_each(builder, &takers, &handed.collect::<Vec<_>>());
        Atom::Value(takers[0])
    });
    let handed = [values(&mut builder, "f"), values(&mut builder, "k")].concat();
    let between = defined(&mut builder, "between", handed.clone(), |builder, _| {
        applied(builder, Atom::Function(hand), atoms(&handed))
    });
    let closures = values(&mut builder, "g");
    let taking = defined(&mut builder, "taking", closures.clone(), |builder, _| {
        apply_each(builder, &closures, &[]);
        Atom::Value(closures[0])
    });
    let acting = acting(&mut builder, false);
    let calling = defined(&mut builder, "calling", vec![], |builder, _| {
        let handed = [taking, acting].map(|function| vec![Atom::Function(function); size]);
        applied(builder, Atom::Function(between), handed.concat())
    });
    ended(
        builder,
        calling,
        vec![hand, between, taking, acting, calling],
    )
}

/// An analysis follows what a module writes, and no more: twice the chain is twice the work, where a round for each link is four times it, and twice the web is four times the text and the work, where a closure read anew for each value it is handed to is eight.
#[test]
fn an_analysis_follows_as_much_as_its_module_writes() {
    let followed = |module: &Module| {
        let following = Following::default();
        heard_by(following.clone(), || {
            Summary::analyze(module, &Analysis::analyze(module));
        });
        following.0.load(Ordering::Relaxed)
    };
    for (shape, modules, under) in [
        ("chain", [32, 64].map(a_chain), 3),
        ("web", [12, 24].map(a_web), 6),
    ] {
        let [once, twice] = modules.map(|module| followed(&module));
        assert!(once > 0, "{shape}: an analysis is counted");
        assert!(twice < under * once, "{shape}: {once}, then {twice}");
    }
}
