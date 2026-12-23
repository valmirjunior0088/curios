//! Small modules drawn at random, each run twice: copying everywhere, and writing where the judgment lets stand what was stated of it at random. The two answer alike.
//!
//! What the judgment shares alike is drawn once: a closure stands for a box, a cell and a host too, each handing on and answering what something else holds.
//!
//! A longer run, `drawn_alike(from..to)` over other seeds, is made by hand where the judgment changes: the rarest fault put into it for trial took thousands of modules to answer wrong.

use {
    super::{
        test_support::{continuation_of, function_of, nat},
        *,
    },
    crate::{Edge, sharing::*, test_support::halt, *},
    std::ops::Range,
};

/// What a drawn value is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Shaped {
    Number,
    /// `(tag, number, number)`.
    Leaf,
    /// `(tag, leaf, leaf, number)`.
    Fork,
    /// A tuple of a fork and a list of two.
    Pair,
    /// A list of so many leaves.
    List(usize),
    /// A closure from a leaf to a leaf.
    Closure,
}

use Shaped::*;

struct Rng(u64);

impl Rng {
    fn below(&mut self, bound: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 >> 11) as usize % bound
    }

    fn one_in(&mut self, bound: usize) -> bool {
        self.below(bound) == 0
    }

    fn of<T: Clone>(&mut self, from: &[T]) -> T {
        from[self.below(from.len())].clone()
    }
}

/// A function a call may name.
#[derive(Clone)]
struct Callable {
    function: FunctionId,
    /// How many times more a recursive one is let call itself, which it takes first.
    rounds: Option<Atom>,
    params: Vec<Shaped>,
    answers: Vec<Shaped>,
}

/// What is named at one point of a block, and what the block does on the way there.
#[derive(Default)]
struct Scope {
    values: Vec<(ValueId, Shaped)>,
    functions: Vec<Callable>,
    steps: Vec<Box<dyn FnOnce(NodeId) -> Node>>,
}

impl Scope {
    /// The same names, where another block begins.
    fn within(&self) -> Scope {
        Scope {
            values: self.values.clone(),
            functions: self.functions.clone(),
            steps: Vec::new(),
        }
    }

    fn named(&self, is: impl Fn(Shaped) -> bool) -> Vec<(ValueId, Shaped)> {
        let named = self.values.iter().filter(|(_, kind)| is(*kind));
        named.copied().collect()
    }
}

/// Where a block goes once it is through.
enum Then {
    Halt,
    /// To the continuation, with these and then a value of each kind.
    Jump(ContinuationId, Vec<Atom>, Vec<Shaped>),
}

struct Drawing {
    module: Module,
    rng: Rng,
    leaf: RowId,
    fork: RowId,
    /// How many more choices, loops, calls and functions may be drawn.
    fuel: usize,
    /// For each value built, those of its kind named where it is.
    into: BTreeMap<ValueId, Vec<ValueId>>,
}

fn literal(value: usize) -> Atom {
    nat(u32::try_from(value).expect("a drawn literal is small"))
}

fn edge(target: ContinuationId, args: Vec<Atom>) -> Edge {
    Edge { target, args }
}

impl Drawing {
    fn value(&mut self, scope: &mut Scope, kind: Shaped) -> ValueId {
        let value = self.module.add_value(None);
        scope.values.push((value, kind));
        value
    }

    fn values(&mut self, scope: &mut Scope, kinds: &[Shaped]) -> Vec<ValueId> {
        kinds.iter().map(|kind| self.value(scope, *kind)).collect()
    }

    /// A value of `kind`, a late one more often, or one built now.
    fn pick(&mut self, scope: &mut Scope, kind: Shaped) -> Atom {
        let named = scope.named(|of| of == kind);
        if named.is_empty() || self.rng.one_in(8) {
            let constant = self.rng.one_in(6);
            return self.build(scope, kind, constant);
        }
        let (one, other) = (self.rng.below(named.len()), self.rng.below(named.len()));
        Atom::Value(named[one.max(other)].0)
    }

    fn picks(&mut self, scope: &mut Scope, kinds: &[Shaped]) -> Vec<Atom> {
        kinds.iter().map(|kind| self.pick(scope, *kind)).collect()
    }

    /// Some list, and how long it is.
    fn pick_list(&mut self, scope: &mut Scope) -> (Atom, usize) {
        let lists = scope.named(|of| matches!(of, List(_)));
        if !lists.is_empty()
            && !self.rng.one_in(8)
            && let (list, List(length)) = self.rng.of(&lists)
        {
            return (Atom::Value(list), length);
        }
        (self.build(scope, List(2), false), 2)
    }

    fn operation(
        &mut self,
        scope: &mut Scope,
        kind: Shaped,
        op: Intrinsic,
        args: Vec<Atom>,
    ) -> Atom {
        let result = self.value(scope, kind);
        scope.steps.push(Box::new(move |next| Node::LetIntrinsic {
            result,
            op,
            args,
            next,
        }));
        Atom::Value(result)
    }

    /// The number `value`, as a literal or as what an operation answers.
    fn number(&mut self, scope: &mut Scope, value: usize) -> Atom {
        match self.rng.one_in(3) {
            true => {
                let args = vec![literal(value), literal(0)];
                self.operation(scope, Number, Intrinsic::NatAdd, args)
            }
            false => literal(value),
        }
    }

    /// Some number below `bound`, out of one met before.
    fn remainder(&mut self, scope: &mut Scope, bound: usize) -> Atom {
        let args = vec![self.pick(scope, Number), literal(bound)];
        self.operation(scope, Number, Intrinsic::NatRem, args)
    }

    fn below(&mut self, scope: &mut Scope, bound: usize) -> Atom {
        match self.rng.one_in(3) {
            true => self.remainder(scope, bound),
            false => literal(self.rng.below(bound)),
        }
    }

    fn row(&self, kind: Shaped) -> (RowId, &'static [Shaped]) {
        match kind {
            Leaf => (self.leaf, &[Number, Number, Number]),
            Fork => (self.fork, &[Number, Leaf, Leaf, Number]),
            Number | Pair | List(_) | Closure => panic!("{kind:?} is no row"),
        }
    }

    fn made(&mut self, scope: &mut Scope, kind: Shaped, value: ValueExpr) -> Atom {
        let into = scope.named(|of| of == kind);
        let result = self.value(scope, kind);
        self.into
            .insert(result, into.into_iter().map(|(of, _)| of).collect());
        scope.steps.push(Box::new(move |next| Node::LetValue {
            result,
            value,
            next,
        }));
        Atom::Value(result)
    }

    /// A value of `kind` built here, of literals alone where it is to be a `constant`.
    fn build(&mut self, scope: &mut Scope, kind: Shaped, constant: bool) -> Atom {
        let kinds = match kind {
            Number => {
                let args = vec![literal(self.rng.below(50)), literal(self.rng.below(50))];
                return match constant {
                    true => args[0].clone(),
                    false => self.operation(scope, Number, Intrinsic::NatAdd, args),
                };
            }
            Leaf | Fork => self.row(kind).1.to_vec(),
            Pair => vec![Fork, List(2)],
            List(length) => vec![Leaf; length],
            Closure => panic!("a closure is made by a node that ends a block"),
        };
        let mut parts = Vec::new();
        for part in kinds {
            parts.push(match constant {
                true => self.build(scope, part, true),
                false => self.pick(scope, part),
            });
        }
        let value = match kind {
            Leaf | Fork => {
                parts[0] = match constant {
                    true => literal(self.rng.below(2)),
                    false => self.below(scope, 2),
                };
                ValueExpr::Row(self.row(kind).0, parts)
            }
            Pair => ValueExpr::Tuple(parts),
            Number | List(_) | Closure => ValueExpr::List(parts),
        };
        self.made(scope, kind, value)
    }

    /// The slots or the fields of `kind`, each with its read and what it holds.
    fn parts(&self, kind: Shaped) -> Vec<(Intrinsic, Shaped)> {
        if kind == Pair {
            return vec![
                (Intrinsic::TupleGet(0), Fork),
                (Intrinsic::TupleGet(1), List(2)),
            ];
        }
        let (row, kinds) = self.row(kind);
        let slots = kinds.iter().enumerate();
        slots
            .map(|(index, kind)| (Intrinsic::RowGet(row, index), *kind))
            .collect()
    }

    fn step(&mut self, scope: &mut Scope) {
        match self.rng.below(14) {
            0 => {
                let kind = self.rng.of(&[Leaf, Fork, Pair, List(2)]);
                let constant = self.rng.one_in(6);
                self.build(scope, kind, constant);
            }
            1..=3 => {
                let kind = self.rng.of(&[Leaf, Fork, Fork, Pair]);
                let of = self.pick(scope, kind);
                let (op, part) = self.rng.of(&self.parts(kind));
                self.operation(scope, part, op, vec![of]);
            }
            // A row taken apart and one built of what it held, which is what a write is for.
            4..=7 => {
                let kind = self.rng.of(&[Leaf, Fork]);
                let of = self.pick(scope, kind);
                let mut atoms = Vec::new();
                for (index, (op, part)) in self.parts(kind).into_iter().enumerate() {
                    atoms.push(match self.rng.below(3) {
                        0 if index == 0 => literal(self.rng.below(2)),
                        0 => self.pick(scope, part),
                        _ => self.operation(scope, part, op, vec![of.clone()]),
                    });
                }
                if self.rng.one_in(4) {
                    atoms.swap(1, 2);
                }
                let row = self.row(kind).0;
                self.made(scope, kind, ValueExpr::Row(row, atoms));
            }
            8 | 9 => {
                let (list, length) = self.pick_list(scope);
                let args = vec![list, self.below(scope, length)];
                self.operation(scope, Leaf, Intrinsic::ListGet, args);
            }
            10 | 11 => {
                let (list, length) = self.pick_list(scope);
                let args = vec![list, self.below(scope, length), self.pick(scope, Leaf)];
                self.operation(scope, List(length), Intrinsic::ListSet, args);
            }
            _ => self.whole_list(scope),
        }
    }

    /// An operation over whole lists.
    fn whole_list(&mut self, scope: &mut Scope) {
        let (list, length) = self.pick_list(scope);
        let start = self.rng.below(length);
        let (answer, op, args) = match self.rng.below(6) {
            0 if length < 3 => {
                let args = vec![list, self.pick(scope, Leaf)];
                (length + 1, Intrinsic::ListAppend, args)
            }
            1 => {
                let args = vec![list, self.number(scope, start)];
                (length - start, Intrinsic::ListRest, args)
            }
            2 => {
                let count = 1 + self.rng.below(length - start);
                let args = vec![list, self.number(scope, start), literal(count)];
                (count, Intrinsic::ListSlice, args)
            }
            3 | 4 if length < 3 => {
                let (other, more) = self.pick_list(scope);
                let op = self
                    .rng
                    .of(&[Intrinsic::ListConcat(2), Intrinsic::ListFlat(2)]);
                (length + more, op, vec![list, other])
            }
            _ => (length, Intrinsic::ListSettle, vec![list]),
        };
        self.operation(scope, List(answer), op, args);
    }

    /// `sum` with every number `of` holds folded into it.
    fn observed(&mut self, scope: &mut Scope, of: Atom, kind: Shaped, sum: Atom) -> Atom {
        let reads = match kind {
            Number => {
                let scaled = vec![sum, literal(31)];
                let scaled = self.operation(scope, Number, Intrinsic::NatMul, scaled);
                return self.operation(scope, Number, Intrinsic::NatAdd, vec![scaled, of]);
            }
            List(length) => (0..length)
                .map(|index| (Intrinsic::ListGet, Leaf, vec![of.clone(), literal(index)]))
                .collect::<Vec<_>>(),
            Leaf | Fork | Pair | Closure => {
                let parts = self.parts(kind).into_iter();
                parts
                    .map(|(op, part)| (op, part, vec![of.clone()]))
                    .collect()
            }
        };
        reads.into_iter().fold(sum, |sum, (op, part, args)| {
            let read = self.operation(scope, part, op, args);
            self.observed(scope, read, part, sum)
        })
    }

    fn kinds(&mut self) -> Vec<Shaped> {
        (0..1 + self.rng.below(2))
            .map(|_| self.rng.of(&[Leaf, Fork, Fork, Pair, List(1), List(2)]))
            .collect()
    }

    /// The block of what `scope` does and then `last`.
    fn finish(&mut self, scope: Scope, last: NodeId) -> NodeId {
        let steps = scope.steps.into_iter().rev();
        steps.fold(last, |next, step| self.module.add_node(step(next)))
    }

    /// `body`, where `continuations` are named.
    fn naming(&mut self, continuations: Vec<ContinuationId>, body: NodeId) -> NodeId {
        self.module.add_node(Node::LetCont {
            continuations,
            body,
        })
    }

    fn switch(&mut self, scrutinee: Atom, nothing: Edge, default: Edge) -> NodeId {
        self.module.add_node(Node::Switch {
            scrutinee,
            cases: BTreeMap::from([(0, nothing)]),
            default: Some(default),
        })
    }

    /// A continuation that takes `kinds` and goes on to `then`.
    fn goes_on(&mut self, scope: &Scope, kinds: &[Shaped], then: &Then) -> ContinuationId {
        let mut scope = scope.within();
        let params = self.values(&mut scope, kinds);
        let body = self.block(scope, then);
        let continuation = self.module.reserve_continuation();
        self.module
            .define_continuation(continuation, continuation_of(params, body));
        continuation
    }

    /// `node`, resuming a continuation of its own that goes on to `then`, or `then` itself where it takes the same.
    fn resumed(
        &mut self,
        scope: Scope,
        then: &Then,
        answers: &[Shaped],
        node: impl FnOnce(ContinuationId) -> Node,
    ) -> NodeId {
        let last = match then {
            Then::Jump(to, first, kinds)
                if first.is_empty() && kinds == answers && self.rng.one_in(2) =>
            {
                self.module.add_node(node(*to))
            }
            Then::Jump(..) | Then::Halt => {
                let resume = self.goes_on(&scope, answers, then);
                let body = self.module.add_node(node(resume));
                self.naming(vec![resume], body)
            }
        };
        self.finish(scope, last)
    }

    fn block(&mut self, mut scope: Scope, then: &Then) -> NodeId {
        for _ in 0..1 + self.rng.below(4) {
            self.step(&mut scope);
        }
        if self.fuel == 0 {
            return self.end(scope, then);
        }
        self.fuel -= 1;
        match self.rng.below(9) {
            0 => self.end(scope, then),
            1 | 2 => self.choice(scope, then),
            3 | 4 => self.rounds(scope, then),
            5 | 6 => self.call(scope, then),
            7 => self.nested(scope, then),
            _ => self.closure(scope, then),
        }
    }

    fn end(&mut self, mut scope: Scope, then: &Then) -> NodeId {
        let last = match then {
            Then::Jump(to, first, kinds) => {
                let args = [first.clone(), self.picks(&mut scope, kinds)].concat();
                Node::ApplyCont(edge(*to, args))
            }
            Then::Halt => {
                let objects = scope.named(|of| !matches!(of, Number | Closure));
                let mut sum = literal(1);
                for _ in 0..1 + self.rng.below(4) {
                    if !objects.is_empty() {
                        let (value, kind) = self.rng.of(&objects);
                        sum = self.observed(&mut scope, Atom::Value(value), kind, sum);
                    }
                }
                halt(vec![sum])
            }
        };
        let last = self.module.add_node(last);
        self.finish(scope, last)
    }

    /// A choice, by a number or by a row's tag, whose arms meet again.
    fn choice(&mut self, mut scope: Scope, then: &Then) -> NodeId {
        let kinds = self.kinds();
        let scrutinee = match self.rng.one_in(2) {
            true => {
                let of = self.pick(&mut scope, Fork);
                self.operation(
                    &mut scope,
                    Number,
                    Intrinsic::RowGet(self.fork, 0),
                    vec![of],
                )
            }
            false => self.remainder(&mut scope, 2),
        };
        let join = self.goes_on(&scope, &kinds, then);
        let meet = Then::Jump(join, Vec::new(), kinds.clone());
        let arm = self.goes_on(&scope, &[], &meet);
        let mut continuations = vec![arm, join];
        let nothing = match self.rng.one_in(2) {
            true => edge(join, self.picks(&mut scope, &kinds)),
            false => {
                continuations.push(self.goes_on(&scope, &[], &meet));
                edge(continuations[2], Vec::new())
            }
        };
        let switch = self.switch(scrutinee, nothing, edge(arm, Vec::new()));
        let last = self.naming(continuations, switch);
        self.finish(scope, last)
    }

    /// Leave by `out` where `count` is nothing left, and otherwise go by what `again` makes of one less.
    fn counted(
        &mut self,
        count: ValueId,
        out: Edge,
        again: impl FnOnce(&mut Self, Atom) -> NodeId,
    ) -> NodeId {
        let (less, round) = (
            self.module.add_value(None),
            self.module.reserve_continuation(),
        );
        let body = again(self, Atom::Value(less));
        self.module
            .define_continuation(round, continuation_of(Vec::new(), body));
        let switch = self.switch(Atom::Value(count), out, edge(round, Vec::new()));
        let next = self.naming(vec![round], switch);
        self.module.add_node(Node::LetIntrinsic {
            result: less,
            op: Intrinsic::NatSub,
            args: vec![Atom::Value(count), literal(1)],
            next,
        })
    }

    /// A loop of up to three rounds.
    fn rounds(&mut self, mut scope: Scope, then: &Then) -> NodeId {
        let kinds = self.kinds();
        let mut args = vec![literal(1 + self.rng.below(3))];
        args.extend(self.picks(&mut scope, &kinds));
        let out = self.goes_on(&scope, &kinds, then);
        let head = self.module.reserve_continuation();
        let mut inside = scope.within();
        let mut params = self.values(&mut inside, &kinds);
        let left = params.iter().copied().map(Atom::Value).collect();
        let count = self.module.add_value(None);
        let body = self.counted(count, edge(out, left), |drawing, less| {
            drawing.block(inside, &Then::Jump(head, vec![less], kinds))
        });
        params.insert(0, count);
        self.module
            .define_continuation(head, continuation_of(params, body));
        let enter = self.module.add_node(Node::ApplyCont(edge(head, args)));
        let last = self.naming(vec![head, out], enter);
        self.finish(scope, last)
    }

    fn call(&mut self, mut scope: Scope, then: &Then) -> NodeId {
        if scope.functions.is_empty() {
            return self.nested(scope, then);
        }
        let callable = self.rng.of(&scope.functions);
        let args = self.picks(&mut scope, &callable.params);
        self.resumed(scope, then, &callable.answers, |return_to| Node::ApplyFun {
            callee: Callee::Known(callable.function),
            args: callable.rounds.into_iter().chain(args).collect(),
            return_to,
        })
    }

    /// A closure called, or run over a list.
    fn closure(&mut self, mut scope: Scope, then: &Then) -> NodeId {
        let closures = scope.named(|of| of == Closure);
        if closures.is_empty() {
            return self.nested(scope, then);
        }
        let closure = self.rng.of(&closures).0;
        if self.rng.one_in(2) {
            let (list, length) = self.pick_list(&mut scope);
            return self.resumed(scope, then, &[List(length)], |return_to| Node::Intrinsic {
                op: IntrinsicCall::ListMap,
                args: vec![list, Atom::Value(closure)],
                return_to,
            });
        }
        let args = self.picks(&mut scope, &[Leaf]);
        self.resumed(scope, then, &[Leaf], |return_to| Node::ApplyFun {
            callee: Callee::Closure(closure),
            args,
            return_to,
        })
    }

    /// A function over what is named here, called by its name from there on or handed on as a closure.
    fn nested(&mut self, scope: Scope, then: &Then) -> NodeId {
        let closure = self.rng.one_in(2);
        let (params, answers, recursive, fuel) = match closure {
            true => (vec![Leaf], vec![Leaf], false, 0),
            false => (self.kinds(), self.kinds(), self.rng.one_in(2), 1),
        };
        let left = mem::replace(&mut self.fuel, fuel);
        let callable = self.function(&scope, params, answers, recursive);
        self.fuel = left;
        let functions = vec![callable.function];
        let body = match closure {
            true => {
                let resume = self.goes_on(&scope, &[Closure], then);
                let handed = edge(resume, vec![Atom::Fun(callable.function)]);
                let body = self.module.add_node(Node::ApplyCont(handed));
                self.naming(vec![resume], body)
            }
            false => {
                let mut scope = scope.within();
                scope.functions.push(callable);
                self.block(scope, then)
            }
        };
        let last = self.module.add_node(Node::LetFun { functions, body });
        self.finish(scope, last)
    }

    /// A function over what `scope` names. A recursive one takes first how many calls of itself may follow one another.
    fn function(
        &mut self,
        scope: &Scope,
        params: Vec<Shaped>,
        answers: Vec<Shaped>,
        recursive: bool,
    ) -> Callable {
        let (function, return_cont) = (
            self.module.reserve_function(),
            self.module.reserve_continuation(),
        );
        let mut inside = scope.within();
        let mut names = self.values(&mut inside, &params);
        let returns = Then::Jump(return_cont, Vec::new(), answers.clone());
        let mut callable = Callable {
            function,
            rounds: None,
            params,
            answers,
        };
        let body = match recursive {
            false => self.block(inside, &returns),
            true => {
                let count = self.module.add_value(None);
                names.insert(0, count);
                let last = self.goes_on(&inside, &[], &returns);
                self.fuel += 1;
                let body = self.counted(count, edge(last, Vec::new()), |drawing, less| {
                    callable.rounds = Some(less);
                    inside.functions = vec![callable.clone()];
                    for _ in 0..drawing.rng.below(3) {
                        drawing.step(&mut inside);
                    }
                    drawing.call(inside, &returns)
                });
                callable.rounds = Some(literal(2));
                self.naming(vec![last], body)
            }
        };
        self.module
            .define_function(function, function_of("drawn", names, return_cont, body));
        callable
    }

    /// Statements drawn for the module, more of them generous than not.
    fn stated(&mut self, shape: &Shape, aggregates: &BTreeSet<ValueId>) -> Stated {
        let (module, rng) = (&self.module, &mut self.rng);
        let mut stated = Stated {
            params: BTreeMap::new(),
            results: BTreeMap::new(),
            shared: BTreeSet::new(),
            slots: BTreeSet::new(),
            rows: BTreeMap::new(),
            lists: BTreeSet::new(),
        };
        for value in aggregates {
            let receiver = match shape.defs.get(value) {
                Some(Def::Param(function, index)) => Receiver::Param(*function, *index),
                Some(Def::ContParam(target, index)) => Receiver::ContParam(*target, *index),
                _ => continue,
            };
            let takes = [Takes::Lent, Takes::Owned, Takes::LentForGood, Takes::Shared];
            let (one, other) = (rng.below(takes.len()), rng.below(takes.len()));
            stated.params.insert(receiver, takes[one.min(other)]);
        }
        for (function, arity) in module.return_arities().iter() {
            for index in 0..arity {
                let result = match shape.accessors.get(&(function, index)) {
                    Some((param, slots)) if !rng.one_in(4) => HandedBack::Read {
                        param: *param,
                        slots: slots.clone(),
                    },
                    _ if rng.one_in(6) => HandedBack::Shared,
                    _ => HandedBack::Owned,
                };
                stated.results.insert((function, index), result);
            }
        }
        for node in shape.place.keys() {
            match &module[*node] {
                Node::LetValue { result, value, .. } => {
                    if rng.one_in(12) {
                        stated.shared.insert(*result);
                    }
                    if let ValueExpr::Row(row, atoms) = value
                        && !shape.constant.contains(result)
                        && !self.into[result].is_empty()
                        && !rng.one_in(8)
                    {
                        let of = rng.of(&self.into[result]);
                        let tag = guard(module, shape, of, *node);
                        let mut slots = written(module, shape, of, *row, atoms, tag);
                        // Now and then one left out, which is then kept and not shown to be.
                        if !slots.is_empty() && rng.one_in(16) {
                            slots.remove(rng.below(slots.len()));
                        }
                        let rebuild = Rebuild {
                            node: *node,
                            of,
                            row: *row,
                            slots,
                        };
                        stated.rows.insert(*node, rebuild);
                    }
                }
                Node::LetIntrinsic { result, op, .. } => {
                    if rng.one_in(12) && Handling::of(*op) != Handling::Part {
                        stated.shared.insert(*result);
                    }
                    if *op == Intrinsic::ListSet && !rng.one_in(8) {
                        stated.lists.insert(*node);
                    }
                }
                _ => {}
            }
        }
        let payload = shape.payload.iter().copied();
        stated.slots = payload.filter(|_| rng.one_in(4)).collect();
        stated
    }
}

fn drawn(seed: u64) -> Drawing {
    let mut module = Module::new();
    let mut row = |name: &str, width: usize| {
        let mut slots = vec![Slot::Opaque; width];
        slots[0] = Slot::Tag;
        module.add_row(Row {
            debug_name: Some(name.into()),
            slots,
        })
    };
    let (leaf, fork) = (row("Leaf", 3), row("Fork", 4));
    let mut drawing = Drawing {
        module,
        rng: Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1),
        leaf,
        fork,
        fuel: 0,
        into: BTreeMap::new(),
    };
    // The first draws of near seeds are near.
    for _ in 0..8 {
        drawing.rng.below(2);
    }
    let mut scope = Scope::default();
    for _ in 0..drawing.rng.below(3) {
        drawing.fuel = 1;
        let (params, answers) = (drawing.kinds(), drawing.kinds());
        let recursive = drawing.rng.one_in(3);
        let callable = drawing.function(&scope, params, answers, recursive);
        scope.functions.push(callable);
    }
    drawing.fuel = 2 + drawing.rng.below(3);
    let (main, return_cont) = (
        drawing.module.reserve_function(),
        drawing.module.reserve_continuation(),
    );
    let body = drawing.block(scope.within(), &Then::Halt);
    // Each names those before it alone.
    let functions = scope.functions.into_iter().rev();
    let body = functions.fold(body, |body, callable| {
        drawing.module.add_node(Node::LetFun {
            functions: vec![callable.function],
            body,
        })
    });
    let main_body = function_of("main", Vec::new(), return_cont, body);
    drawing.module.define_function(main, main_body);
    drawing.module.set_entry(main);
    drawing
}

/// What a run holds under a name.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Datum {
    Number(u64),
    /// A row or a tuple.
    Object(usize),
    /// A window of a store, which other lists may be windows of: where it starts, and how long it is.
    Window(usize, usize, usize),
    /// A function, and what was named where it was made.
    Function(FunctionId, usize),
}

impl Datum {
    fn number(self) -> u64 {
        match self {
            Datum::Number(number) => number,
            other => panic!("{other:?} is no number"),
        }
    }

    fn index(self) -> usize {
        usize::try_from(self.number()).expect("a drawn index is small")
    }

    fn object(self) -> usize {
        match self {
            Datum::Object(object) => object,
            other => panic!("{other:?} is no object"),
        }
    }

    fn window(self) -> (usize, usize, usize) {
        match self {
            Datum::Window(store, start, length) => (store, start, length),
            other => panic!("{other:?} is no list"),
        }
    }
}

#[derive(Clone, Default)]
struct Names {
    values: BTreeMap<ValueId, Datum>,
    /// What was named where each function was made.
    functions: BTreeMap<FunctionId, usize>,
}

impl Names {
    fn held(&self, atom: &Atom) -> Datum {
        match atom {
            Atom::Value(value) => self.values[value],
            Atom::Fun(function) => Datum::Function(*function, self.functions[function]),
            Atom::Literal(Literal::Nat(number)) => Datum::Number(u64::from(
                u32::try_from(number).expect("a drawn literal is small"),
            )),
            other => panic!("no {other:?} is drawn"),
        }
    }

    fn all(&self, atoms: &[Atom]) -> Vec<Datum> {
        atoms.iter().map(|atom| self.held(atom)).collect()
    }
}

/// One run of a module, writing where `rows` and `lists` say. An operation that may answer the storage it was handed always does.
struct Run<'a> {
    module: &'a Module,
    constant: &'a BTreeSet<ValueId>,
    rows: &'a BTreeMap<NodeId, Rebuild>,
    lists: &'a BTreeSet<NodeId>,
    heap: Vec<Vec<Datum>>,
    /// What was named where each function was made.
    made: Vec<Names>,
    /// Each constant met, which is built once.
    constants: BTreeMap<NodeId, Datum>,
    steps: usize,
}

impl Run<'_> {
    fn object(&mut self, parts: Vec<Datum>) -> usize {
        self.heap.push(parts);
        self.heap.len() - 1
    }

    fn list(&mut self, elements: Vec<Datum>) -> Datum {
        let length = elements.len();
        Datum::Window(self.object(elements), 0, length)
    }

    fn elements(&self, list: Datum) -> Vec<Datum> {
        let (store, start, length) = list.window();
        self.heap[store][start..start + length].to_vec()
    }

    /// `list` with `more` past its end, in its own store where nothing stands there. A constant's has no room for more.
    fn extended(&mut self, list: Datum, more: Vec<Datum>) -> Datum {
        let (store, start, length) = list.window();
        let of_store = |built: &Datum| matches!(built, Datum::Window(of, ..) if *of == store);
        if self.heap[store].len() != start + length || self.constants.values().any(of_store) {
            let elements = [self.elements(list), more].concat();
            return self.list(elements);
        }
        let length = length + more.len();
        self.heap[store].extend(more);
        Datum::Window(store, start, length)
    }

    fn operation(&mut self, node: NodeId, op: Intrinsic, args: &[Datum]) -> Datum {
        match op {
            Intrinsic::NatAdd => Datum::Number(args[0].number().wrapping_add(args[1].number())),
            Intrinsic::NatMul => Datum::Number(args[0].number().wrapping_mul(args[1].number())),
            Intrinsic::NatSub => Datum::Number(args[0].number().saturating_sub(args[1].number())),
            Intrinsic::NatRem => Datum::Number(args[0].number() % args[1].number()),
            Intrinsic::RowGet(_, index) | Intrinsic::TupleGet(index) => {
                self.heap[args[0].object()][index]
            }
            Intrinsic::ListGet => self.elements(args[0])[args[1].index()],
            Intrinsic::ListSet => {
                let list = match self.lists.contains(&node) {
                    true => args[0],
                    false => self.list(self.elements(args[0])),
                };
                let (store, start, length) = list.window();
                self.heap[store][start..start + length][args[1].index()] = args[2];
                list
            }
            Intrinsic::ListAppend => self.extended(args[0], vec![args[1]]),
            Intrinsic::ListConcat(2) | Intrinsic::ListFlat(2) => {
                self.extended(args[0], self.elements(args[1]))
            }
            Intrinsic::ListRest => {
                let ((store, start, length), from) = (args[0].window(), args[1].index());
                Datum::Window(store, start + from, length - from)
            }
            Intrinsic::ListSlice => {
                let (store, start, _) = args[0].window();
                Datum::Window(store, start + args[1].index(), args[2].index())
            }
            Intrinsic::ListSettle => args[0],
            other => panic!("no {other:?} is drawn"),
        }
    }

    fn built(&mut self, node: NodeId, result: ValueId, value: &ValueExpr, names: &Names) -> Datum {
        if let Some(rebuild) = self.rows.get(&node) {
            let into = names.values[&rebuild.of];
            for (slot, atom) in &rebuild.slots {
                self.heap[into.object()][*slot] = names.held(atom);
            }
            return into;
        }
        if let Some(constant) = self.constants.get(&node) {
            return *constant;
        }
        let built = match value {
            ValueExpr::Row(_, atoms) | ValueExpr::Tuple(atoms) => {
                Datum::Object(self.object(names.all(atoms)))
            }
            ValueExpr::List(atoms) => self.list(names.all(atoms)),
            other => panic!("no {other:?} is drawn"),
        };
        if self.constant.contains(&result) {
            self.constants.insert(node, built);
        }
        built
    }

    /// What calling `function` with `args` answers, or what the module halts with.
    fn call(&mut self, function: Datum, args: Vec<Datum>) -> Vec<Datum> {
        let Datum::Function(function, made) = function else {
            panic!("{function:?} is called");
        };
        let module = self.module;
        let definition = &module[function];
        let mut names = self.made[made].clone();
        let params = definition.params.iter().copied();
        names.values.extend(params.zip(args));
        let mut at = definition.body;
        loop {
            self.steps += 1;
            assert!(self.steps < 1_000_000, "a drawn module ends");
            let (target, answers) = match &module[at] {
                Node::LetValue {
                    result,
                    value,
                    next,
                } => {
                    let built = self.built(at, *result, value, &names);
                    names.values.insert(*result, built);
                    at = *next;
                    continue;
                }
                Node::LetIntrinsic {
                    result,
                    op,
                    args,
                    next,
                } => {
                    let answer = self.operation(at, *op, &names.all(args));
                    names.values.insert(*result, answer);
                    at = *next;
                    continue;
                }
                Node::LetFun { functions, body } => {
                    let made = functions
                        .iter()
                        .map(|function| (*function, self.made.len()));
                    names.functions.extend(made);
                    self.made.push(names.clone());
                    at = *body;
                    continue;
                }
                Node::LetCont { body, .. } => {
                    at = *body;
                    continue;
                }
                Node::ApplyFun {
                    callee,
                    args,
                    return_to,
                } => {
                    let callee = match callee {
                        Callee::Known(function) => names.held(&Atom::Fun(*function)),
                        Callee::Closure(closure) => names.values[closure],
                    };
                    (*return_to, self.call(callee, names.all(args)))
                }
                Node::Intrinsic {
                    op: IntrinsicCall::ListMap,
                    args,
                    return_to,
                } => {
                    let args = names.all(args);
                    let elements = self.elements(args[0]).into_iter();
                    let mapped = elements
                        .flat_map(|element| self.call(args[1], vec![element]))
                        .collect();
                    (*return_to, vec![self.list(mapped)])
                }
                Node::ApplyCont(edge) => (edge.target, names.all(&edge.args)),
                Node::Switch {
                    scrutinee,
                    cases,
                    default,
                } => {
                    let key = names.held(scrutinee).number();
                    let case = cases.iter().find(|(case, _)| u64::from(**case) == key);
                    let edge = case.map(|(_, edge)| edge).or(default.as_ref());
                    let edge = edge.expect("a drawn switch has a default");
                    (edge.target, names.all(&edge.args))
                }
                Node::Halt { args, .. } => return names.all(args),
                other => panic!("no {other:?} is drawn"),
            };
            if target == definition.return_cont {
                return answers;
            }
            let params = module[target].params.iter().copied();
            names.values.extend(params.zip(answers));
            at = module[target].body;
        }
    }
}

fn answer(
    module: &Module,
    constant: &BTreeSet<ValueId>,
    rows: &BTreeMap<NodeId, Rebuild>,
    lists: &BTreeSet<NodeId>,
) -> u64 {
    let entry = module.entry().expect("a drawn module has an entry");
    let mut run = Run {
        module,
        constant,
        rows,
        lists,
        heap: Vec::new(),
        made: vec![Names::default()],
        constants: BTreeMap::new(),
        steps: 0,
    };
    run.call(Datum::Function(entry, 0), Vec::new())[0].number()
}

/// Draw a module for each seed and hold the two runs of each to one answer: how many writes stood.
fn drawn_alike(seeds: Range<u64>) -> usize {
    let mut writes = 0;
    for seed in seeds {
        let mut drawing = drawn(seed);
        if let Err(error) = drawing.module.verify() {
            panic!("seed {seed}: {error:?}\n{}", drawing.module);
        }
        let module = drawing.module.clone();
        let shape = Shape::of(&module);
        let (tags, aggregates) = (constant_tags(&module, &shape), aggregates(&module, &shape));
        let stated = drawing.stated(&shape, &aggregates);
        let stands = settle(&Believed::of(&module, &shape, &aggregates, &tags), stated);
        writes += stands.rows.len() + stands.lists.len();
        let copied = answer(&module, &shape.constant, &BTreeMap::new(), &BTreeSet::new());
        let written = answer(&module, &shape.constant, &stands.rows, &stands.lists);
        assert_eq!(
            copied, written,
            "seed {seed}, writing at {:?} and {:?}\n{module}",
            stands.rows, stands.lists
        );
    }
    writes
}

#[test]
fn what_stands_answers_as_a_copy_does() {
    let writes = drawn_alike(1..1_001);
    assert!(writes > 500, "only {writes} writes stood");
}
