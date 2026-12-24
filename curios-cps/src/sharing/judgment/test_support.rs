//! A module written forward, with what is stated of it, and the judgment's answer to it.

use {
    super::*,
    crate::{Edge, sharing::*, test_support::*, *},
    curios_num::Natural,
};

/// The two constructors of [`Forged`]'s one row, `(tag, slot, slot, number)`.
pub const A: u32 = 0;
pub const B: u32 = 1;

pub fn nat(value: u32) -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(value)))
}

/// Nothing in a slot.
pub const NONE: Atom = Atom::Filler;

/// A module built node after node, `main` from its first. Everything is stated owned until a test states otherwise, and no write is made that a test does not propose.
pub struct Forged {
    module: Module,
    row: RowId,
    /// The node the next one is written at.
    at: NodeId,
    /// The return continuation of the function being written.
    returns: ContinuationId,
    taken: BTreeMap<ValueId, Takes>,
    results: BTreeMap<FunctionId, HandedBack>,
    shared: BTreeSet<ValueId>,
    slots: BTreeSet<SlotKey>,
    rows: Vec<Rebuild>,
    lists: BTreeSet<NodeId>,
}

impl Forged {
    pub fn new() -> Self {
        let mut module = Module::new();
        let row = module.add_row(Row {
            debug_name: Some("T".into()),
            slots: vec![Slot::Tag, Slot::Opaque, Slot::Opaque, Slot::Opaque],
        });
        let (main, returns, body) = (
            module.reserve_function(),
            module.reserve_continuation(),
            module.reserve_node(),
        );
        module.define_function(main, function_of("main", Vec::new(), returns, body));
        module.set_entry(main);
        Forged {
            module,
            row,
            at: body,
            returns,
            taken: BTreeMap::new(),
            results: BTreeMap::new(),
            shared: BTreeSet::new(),
            slots: BTreeSet::new(),
            rows: Vec::new(),
            lists: BTreeSet::new(),
        }
    }

    fn value(&mut self, name: &str) -> ValueId {
        self.module.add_value(Some(name.into()))
    }

    /// Write `node` here, whose next is the node it is handed, and answer where it stands.
    fn then(&mut self, node: impl FnOnce(NodeId) -> Node) -> NodeId {
        let next = self.module.reserve_node();
        self.module.define_node(self.at, node(next));
        mem::replace(&mut self.at, next)
    }

    pub fn end(&mut self, node: Node) {
        self.module.define_node(self.at, node);
    }

    pub fn op(&mut self, name: &str, op: Intrinsic, args: Vec<Atom>) -> Atom {
        let result = self.value(name);
        self.then(|next| Node::LetIntrinsic {
            result,
            op,
            args,
            next,
        });
        Atom::Value(result)
    }

    fn made(&mut self, name: &str, value: ValueExpr) -> (Atom, NodeId) {
        let result = self.value(name);
        let node = self.then(|next| Node::LetValue {
            result,
            value,
            next,
        });
        (Atom::Value(result), node)
    }

    /// A number no constant is.
    pub fn number(&mut self, value: u32) -> Atom {
        self.op("v", Intrinsic::NatAdd, vec![nat(value), nat(0)])
    }

    pub fn row(&mut self, name: &str, tag: Atom, first: Atom, second: Atom, number: u32) -> Atom {
        let number = self.number(number);
        self.made(
            name,
            ValueExpr::Row(self.row, vec![tag, first, second, number]),
        )
        .0
    }

    pub fn a(&mut self, name: &str, first: Atom, second: Atom, number: u32) -> Atom {
        self.row(name, nat(A), first, second, number)
    }

    pub fn b(&mut self, name: &str, first: Atom, number: u32) -> Atom {
        self.row(name, nat(B), first, NONE, number)
    }

    /// The row of `atoms`, built of literals alone where a test wants a constant.
    pub fn row_of(&mut self, name: &str, atoms: [Atom; 4]) -> Atom {
        self.made(name, ValueExpr::Row(self.row, atoms.to_vec())).0
    }

    /// The row of `atoms` written into `into`, the slots `kept` left as they stand.
    pub fn write(&mut self, name: &str, atoms: [Atom; 4], into: &Atom, kept: &[usize]) -> Atom {
        let slots = atoms
            .iter()
            .cloned()
            .enumerate()
            .filter(|(slot, _)| !kept.contains(slot))
            .collect();
        let (built, node) = self.made(name, ValueExpr::Row(self.row, atoms.to_vec()));
        self.rows.push(Rebuild {
            node,
            of: value_of(into),
            row: self.row,
            slots,
        });
        built
    }

    /// `A(first, second, number)` written whole into `into`.
    pub fn a_into(
        &mut self,
        name: &str,
        first: Atom,
        second: Atom,
        number: u32,
        into: &Atom,
    ) -> Atom {
        let number = self.number(number);
        self.write(name, [nat(A), first, second, number], into, &[])
    }

    /// A constant of the constructor `A` of a row that is not the module's own.
    pub fn constant_of_another_row(&mut self, name: &str) -> Atom {
        let row = self.module.add_row(Row {
            debug_name: Some("U".into()),
            slots: vec![Slot::Tag],
        });
        self.made(name, ValueExpr::Row(row, vec![nat(A)])).0
    }

    /// `(word, held)` of a row that holds no tag, something else holding what that row's second slot holds where it is `shared`.
    pub fn untagged(&mut self, name: &str, word: Atom, held: Atom, shared: bool) -> (RowId, Atom) {
        let row = self.module.add_row(Row {
            debug_name: Some("U".into()),
            slots: vec![Slot::Nat, Slot::Opaque],
        });
        if shared {
            self.slots.insert((row, None, 1));
        }
        (
            row,
            self.made(name, ValueExpr::Row(row, vec![word, held])).0,
        )
    }

    pub fn tuple(&mut self, name: &str, atoms: Vec<Atom>) -> Atom {
        self.made(name, ValueExpr::Tuple(atoms)).0
    }

    pub fn list(&mut self, name: &str, atoms: Vec<Atom>) -> Atom {
        self.made(name, ValueExpr::List(atoms)).0
    }

    /// The first slot of `of`, or its second.
    pub fn slot(&mut self, name: &str, of: &Atom, slot: usize) -> Atom {
        self.op(
            name,
            Intrinsic::RowGet(self.row, slot + 1),
            vec![of.clone()],
        )
    }

    /// The number of `of`.
    pub fn number_of(&mut self, of: &Atom) -> Atom {
        self.op("n", Intrinsic::RowGet(self.row, 3), vec![of.clone()])
    }

    pub fn element(&mut self, name: &str, of: &Atom, index: Atom) -> Atom {
        self.op(name, Intrinsic::ListGet, vec![of.clone(), index])
    }

    pub fn set(&mut self, name: &str, of: &Atom, index: Atom, element: Atom) -> Atom {
        self.op(name, Intrinsic::ListSet, vec![of.clone(), index, element])
    }

    pub fn set_in_place(&mut self, name: &str, of: &Atom, index: Atom, element: Atom) -> Atom {
        self.lists.insert(self.at);
        self.set(name, of, index, element)
    }

    /// Go on in a continuation of its own, entered by the node `enter` answers for it, with its `params`.
    fn go_on(&mut self, params: &[&str], enter: impl FnOnce(ContinuationId) -> Node) -> Vec<Atom> {
        let (target, params) = self.continuation(params);
        let entering = self.module.reserve_node();
        self.end(Node::LetCont {
            continuations: vec![target],
            body: entering,
        });
        self.module.define_node(entering, enter(target));
        self.at = self.module[target].body;
        params
    }

    fn continuation(&mut self, params: &[&str]) -> (ContinuationId, Vec<Atom>) {
        let (target, body) = (
            self.module.reserve_continuation(),
            self.module.reserve_node(),
        );
        let params = params
            .iter()
            .map(|name| self.value(name))
            .collect::<Vec<_>>();
        self.module
            .define_continuation(target, continuation_of(params.clone(), body));
        (target, params.into_iter().map(Atom::Value).collect())
    }

    /// A continuation of `params` that `body` writes, and `entered` may name before it.
    pub fn with<const N: usize>(
        &mut self,
        params: [&str; N],
        body: impl FnOnce(&mut Self, ContinuationId, [Atom; N]),
    ) -> ContinuationId {
        let (target, params) = self.continuation(&params);
        let within = self.module.reserve_node();
        self.end(Node::LetCont {
            continuations: vec![target],
            body: within,
        });
        self.at = self.module[target].body;
        body(
            self,
            target,
            params.try_into().expect("as many as were named"),
        );
        self.at = within;
        target
    }

    pub fn jump(&mut self, target: ContinuationId, args: Vec<Atom>) {
        self.end(Node::ApplyCont(Edge { target, args }));
    }

    /// Where `test` is not zero `yes`, and where it is `no`.
    pub fn choose(&mut self, test: &Atom, yes: impl FnOnce(&mut Self), no: impl FnOnce(&mut Self)) {
        self.switch(test, 0, no, yes);
    }

    /// Where the tag of `of` is `tag` `yes`, and where it is another `no`, which says nothing of which.
    pub fn is(
        &mut self,
        of: &Atom,
        tag: u32,
        yes: impl FnOnce(&mut Self),
        no: impl FnOnce(&mut Self),
    ) {
        let key = tag;
        let tag = self.op("tag", Intrinsic::RowGet(self.row, 0), vec![of.clone()]);
        self.switch(&tag, key, yes, no);
    }

    fn switch(
        &mut self,
        test: &Atom,
        key: u32,
        case: impl FnOnce(&mut Self),
        default: impl FnOnce(&mut Self),
    ) {
        let ((one, _), (other, _)) = (self.continuation(&[]), self.continuation(&[]));
        let choosing = self.module.reserve_node();
        self.end(Node::LetCont {
            continuations: vec![one, other],
            body: choosing,
        });
        let edge = |target| Edge {
            target,
            args: Vec::new(),
        };
        self.module.define_node(
            choosing,
            Node::Switch {
                scrutinee: test.clone(),
                cases: BTreeMap::from([(key, edge(one))]),
                default: Some(edge(other)),
            },
        );
        self.at = self.module[one].body;
        case(self);
        self.at = self.module[other].body;
        default(self);
    }

    /// A box holding `held`.
    pub fn boxed(&mut self, held: Atom) -> Atom {
        self.answered_by_a_box("box", BoxOp::New, held)
    }

    /// What `of` holds, which it goes on holding.
    pub fn unboxed(&mut self, name: &str, of: &Atom) -> Atom {
        self.answered_by_a_box(name, BoxOp::Get, of.clone())
    }

    fn answered_by_a_box(&mut self, name: &str, op: BoxOp, arg: Atom) -> Atom {
        let answer = self
            .go_on(&[name], |return_to| Node::Box {
                op,
                args: vec![arg],
                return_to,
            })
            .remove(0);
        self.takes(&answer, Takes::Shared);
        answer
    }

    /// `of` holds `held` from here on.
    pub fn put(&mut self, of: &Atom, held: Atom) {
        self.go_on(&[], |return_to| Node::Box {
            op: BoxOp::Set,
            args: vec![of.clone(), held],
            return_to,
        });
    }

    /// A function that reads the number of `captured` whenever it is called, and escapes.
    pub fn captured(&mut self, captured: &Atom) {
        let function = self.function("closure", [], |m, _, []| {
            let number = m.number_of(captured);
            m.hand_back(number);
        });
        self.boxed(Atom::Fun(function));
    }

    /// A function of `params` that `body` writes, defined where the module's entry begins.
    pub fn function<const N: usize>(
        &mut self,
        name: &str,
        params: [&str; N],
        body: impl FnOnce(&mut Self, FunctionId, [Atom; N]),
    ) -> FunctionId {
        let (function, returns, start) = (
            self.module.reserve_function(),
            self.module.reserve_continuation(),
            self.module.reserve_node(),
        );
        let params = params.map(|name| self.value(name));
        self.module
            .define_function(function, function_of(name, params.to_vec(), returns, start));
        self.then(|body| Node::LetFun {
            functions: vec![function],
            body,
        });
        let outer = (self.at, mem::replace(&mut self.returns, returns));
        self.at = start;
        body(self, function, params.map(Atom::Value));
        (self.at, self.returns) = outer;
        function
    }

    pub fn call(&mut self, name: &str, function: FunctionId, args: Vec<Atom>) -> Atom {
        self.go_on(&[name], |return_to| Node::ApplyFun {
            callee: Callee::Known(function),
            args,
            return_to,
        })
        .remove(0)
    }

    pub fn hand_back(&mut self, answer: Atom) {
        self.jump(self.returns, vec![answer]);
    }

    /// End by reading the number of `of`.
    pub fn end_reading(&mut self, of: &Atom) {
        let number = self.number_of(of);
        self.end(halt(vec![number]));
    }

    pub fn takes(&mut self, param: &Atom, taken: Takes) {
        self.taken.insert(value_of(param), taken);
    }

    pub fn answers(&mut self, function: FunctionId, answer: HandedBack) {
        self.results.insert(function, answer);
    }

    /// What `function` hands back is stated a read of `slot` of its first parameter.
    pub fn answers_slot(&mut self, function: FunctionId, slot: usize) {
        let slots = BTreeSet::from([(self.row, None, slot + 1)]);
        self.answers(function, HandedBack::Read { param: 0, slots });
    }

    /// Something else may hold what `made` is made.
    pub fn shares(&mut self, made: &Atom) {
        self.shared.insert(value_of(made));
    }

    /// Something else may hold what the first slot under `tag` holds, or the second.
    pub fn shares_slot(&mut self, tag: u32, slot: usize) {
        self.slots.insert((self.row, Some(tag), slot + 1));
    }

    /// What the search writes in place, nothing being stated.
    pub fn found(&self) -> Vec<String> {
        rebuilt(&self.module)
    }

    /// Why each write the search proposed and gave up was refused, nothing being stated.
    pub fn given_up(&self) -> Vec<Reason> {
        let refused = planned(&self.module).writes().refused;
        refused.values().map(|refused| refused.reason).collect()
    }

    /// How many writes stand of the most that can be stated, no function being copied.
    pub fn standing(&self) -> usize {
        let module = &self.module;
        let shape = Shape::of(module);
        let (aggregates, tags) = (aggregates(module, &shape), constant_tags(module, &shape));
        let believed = Believed::of(module, &shape, &aggregates, &tags);
        let versions = Versions {
            base: generous(&believed),
            ..Versions::default()
        };
        let stands = settled(&believed, versions).base;
        stands.rows.len() + stands.lists.len()
    }

    /// What the judgment refuses, walking each function once.
    pub fn refusals(&self) -> BTreeSet<(Reason, String)> {
        self.module
            .verify()
            .unwrap_or_else(|error| panic!("{error}\n{}", self.module));
        let module = &self.module;
        let shape = Shape::of(module);
        let (aggregates, tags) = (aggregates(module, &shape), constant_tags(module, &shape));
        let believed = Believed::of(module, &shape, &aggregates, &tags);
        let versions = Versions {
            base: self.stated(&aggregates),
            ..Versions::default()
        };
        module
            .live_functions()
            .flat_map(|(function, _)| believed.judge(&versions, function, World::Base))
            .map(|refusal| {
                let name = refusal
                    .of
                    .and_then(|of| module.value(of)?.debug_name.clone());
                (refusal.reason, name.unwrap_or_default())
            })
            .collect()
    }

    fn stated(&self, aggregates: &BTreeSet<ValueId>) -> Stated {
        let module = &self.module;
        let mut params = BTreeMap::new();
        let mut results = BTreeMap::new();
        let taken = |param: &ValueId| self.taken.get(param).copied().unwrap_or(Takes::Owned);
        let may_hold = |param: &ValueId| aggregates.contains(param);
        for (function, definition) in module.live_functions() {
            for (index, param) in definition
                .params
                .iter()
                .enumerate()
                .filter(|(_, param)| may_hold(param))
            {
                params.insert(Receiver::Param(function, index), taken(param));
            }
        }
        for (continuation, definition) in module.live_continuations() {
            for (index, param) in definition
                .params
                .iter()
                .enumerate()
                .filter(|(_, param)| may_hold(param))
            {
                params.insert(Receiver::ContParam(continuation, index), taken(param));
            }
        }
        for (function, arity) in module.return_arities().iter() {
            for index in 0..arity {
                let answer = self.results.get(&function).cloned();
                results.insert((function, index), answer.unwrap_or(HandedBack::Owned));
            }
        }
        Stated {
            params,
            results,
            shared: self.shared.clone(),
            slots: self.slots.clone(),
            rows: self
                .rows
                .iter()
                .map(|rebuild| (rebuild.node, vec![rebuild.clone()]))
                .collect(),
            lists: self.lists.clone(),
            refused: BTreeMap::new(),
        }
    }
}

fn value_of(atom: &Atom) -> ValueId {
    match atom {
        Atom::Value(value) => *value,
        Atom::Literal(_) | Atom::Fun(_) | Atom::Filler => panic!("{atom:?} is no value"),
    }
}

pub fn continuation_of(params: Vec<ValueId>, body: NodeId) -> Continuation {
    Continuation {
        lineage: None,
        debug_name: None,
        params,
        body,
        terminates: false,
    }
}

pub fn function_of(
    name: &str,
    params: Vec<ValueId>,
    return_cont: ContinuationId,
    body: NodeId,
) -> Function {
    Function {
        lineage: None,
        debug_name: Some(name.into()),
        params,
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates: false,
    }
}

/// What stands of `versions`, which refuses nothing where every version some call reaches is judged once more.
pub fn settled(believed: &Believed<'_>, versions: Versions) -> Versions {
    let stands = settle(believed, versions);
    for (function, world) in stands.reached(believed) {
        let refusals = believed.judge(&stands, function, world);
        assert!(
            refusals.is_empty(),
            "{function} still refuses {refusals:?}\n{}",
            believed.module
        );
    }
    stands
}

/// `module` is refused for `reason` at `name`, and `control` for nothing.
pub fn refused(module: Forged, reason: Reason, name: &str, control: Forged) {
    let refusals = module.refusals();
    assert!(
        refusals.contains(&(reason, name.into())),
        "{refusals:?}\n{}",
        module.module
    );
    accepted(control);
}

pub fn accepted(module: Forged) {
    let refusals = module.refusals();
    assert!(refusals.is_empty(), "{refusals:?}\n{}", module.module);
}

/// A module whose `t1` is an `A` of the number 11 and nothing else.
pub fn with_t1() -> (Forged, Atom) {
    let mut m = Forged::new();
    let t1 = m.a("t1", NONE, NONE, 11);
    (m, t1)
}
