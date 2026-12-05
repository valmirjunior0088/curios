//! The verifier: the structure every pass may assume of a module, the rows and lexical scope a round boundary promises on top, and the scope walk a [`Scopes`] starts from.

use {
    super::{
        Atom, Callee, ContinuationId, Edge, Function, FunctionId, Intrinsic, IntrinsicCall, Module,
        Node, NodeId, Panic, RowId, Scopes, ValueExpr, ValueId, atoms, function_nodes,
    },
    curios_common::Sorted,
    std::{
        collections::{BTreeMap, BTreeSet},
        fmt,
        hash::Hash,
    },
};

/// The names a region may use: what encloses it, with what it binds, persistent, so a region's set is its parent's with the names it adds and shares every node of it. A region nested n deep sees every function, value and continuation bound above it, so a set copied into each region would cost the square of the nesting.
#[derive(Debug, Clone)]
pub struct InScope<T>(Sorted<T, ()>);

impl<T> Default for InScope<T> {
    fn default() -> Self {
        Self(Sorted::default())
    }
}

impl<T: Ord + Hash + Clone> InScope<T> {
    /// The scope holding `name` alone.
    fn of(name: T) -> Self {
        let mut scope = Self::default();
        scope.insert(name);
        scope
    }

    pub fn insert(&mut self, name: T) {
        self.0.insert(name, ());
    }

    /// Whether a region of this scope may use `name`.
    pub fn contains(&self, name: &T) -> bool {
        self.0.contains_key(name)
    }
}

impl<T: Ord + Hash + Clone> Extend<T> for InScope<T> {
    fn extend<I: IntoIterator<Item = T>>(&mut self, names: I) {
        for name in names {
            self.insert(name);
        }
    }
}

/// What the module's functions state about returning: which continuation is whose sentinel, and how many values each hands back.
///
/// The two travel together because every arity question needs both — whether a transfer is a return at all, and how wide a return is — so they are one parameter rather than two threaded in parallel through the verifier.
struct ReturnFacts<'a> {
    owners: &'a BTreeMap<ContinuationId, FunctionId>,
    arities: &'a BTreeMap<FunctionId, usize>,
}

impl ReturnFacts<'_> {
    /// How many values `function` returns, reading absence as the single value a function returns unless a protocol widened it.
    fn arity(&self, function: FunctionId) -> usize {
        self.arities.get(&function).copied().unwrap_or(1)
    }
}

#[derive(Debug, Clone)]
pub struct VerifyError(pub String);

impl fmt::Display for VerifyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for VerifyError {}

/// A value a node binds, bound here and nowhere else; `noun` names it in the duplicate-binding message.
struct ScopeBinding {
    value: ValueId,
    noun: &'static str,
}

/// A pending region in a walk over lexical structure, carrying the scope that region sees.
enum ScopeTask {
    Function {
        function: FunctionId,
        values: InScope<ValueId>,
        functions: InScope<FunctionId>,
    },
    Node {
        /// The function the node belongs to. It names the region in a verification message and is needed for nothing else, so a walk that reports nothing has none.
        owner: Option<FunctionId>,
        node: NodeId,
        values: InScope<ValueId>,
        functions: InScope<FunctionId>,
        continuations: InScope<ContinuationId>,
    },
}

/// What one region contributes to a lexical walk: the names it binds, and the regions below it.
#[derive(Default)]
struct ScopeStep {
    values: Vec<ScopeBinding>,
    functions: Vec<FunctionId>,
    tasks: Vec<ScopeTask>,
}

type NodeTask = (
    Option<FunctionId>,
    NodeId,
    InScope<ValueId>,
    InScope<FunctionId>,
    InScope<ContinuationId>,
);

/// The twins of a module the frame bound rewrote ([`bound_frames`](crate::bound_frames)): a twin stands for its function, binding under the same values what that function's own body binds and naming what it defines.
#[derive(Default)]
struct Twinned {
    /// The function each twin stands for.
    of: BTreeMap<FunctionId, FunctionId>,
    /// The function each function of a twin's extent stands for: the twin's, and every function defined within it.
    within: BTreeMap<FunctionId, FunctionId>,
}

/// The bookkeeping a lexical *verification* walk carries on top of the scope rules: which names have been bound, and which regions are still to visit.
#[derive(Default)]
struct ScopeVerifier {
    bound_functions: BTreeSet<FunctionId>,
    /// Each value bound, by the function whose own body binds it.
    bound_values: BTreeMap<ValueId, FunctionId>,
    /// Each value a twin's extent binds, by the function the twin stands for.
    bound_again: BTreeMap<ValueId, FunctionId>,
    function_work: Vec<(FunctionId, InScope<ValueId>, InScope<FunctionId>)>,
    node_work: Vec<NodeTask>,
}

impl ScopeVerifier {
    /// Record what `step` binds in `owner`'s own body, rejecting a name bound twice, then queue the regions below it. A value bound within a twin's extent, `stood` the function that twin stands for, is bound there once beside its binding in that function.
    fn admit(
        &mut self,
        step: ScopeStep,
        owner: FunctionId,
        stood: Option<FunctionId>,
    ) -> Result<(), VerifyError> {
        let ScopeStep {
            values,
            functions,
            tasks,
        } = step;
        for function in functions {
            if !self.bound_functions.insert(function) {
                return Err(VerifyError(format!(
                    "function {function} is bound more than once"
                )));
            }
        }
        for ScopeBinding { value, noun } in values {
            let bound = match stood {
                Some(function) => self.bound_again.insert(value, function),
                None => self.bound_values.insert(value, owner),
            };
            if bound.is_some() {
                return Err(VerifyError(format!(
                    "{noun} {value} is bound more than once"
                )));
            }
        }
        self.queue(tasks);
        Ok(())
    }

    /// Queue the regions below a step without deciding anything about what it binds. The recording walk takes this route rather than [`Self::admit`]: it reports nothing, so a name bound twice is not its to refuse, and refusing one would drop the whole region beneath it from a set whose incompleteness costs optimizations.
    fn queue(&mut self, tasks: Vec<ScopeTask>) {
        for task in tasks {
            match task {
                ScopeTask::Function {
                    function,
                    values,
                    functions,
                } => self.function_work.push((function, values, functions)),
                ScopeTask::Node {
                    owner,
                    node,
                    values,
                    functions,
                    continuations,
                } => self
                    .node_work
                    .push((owner, node, values, functions, continuations)),
            }
        }
    }
}

/// The clauses a verification checks beside the structural ones.
#[derive(Clone, Copy)]
enum Clauses {
    /// None: a round's close.
    Structure,
    /// The row vocabulary, but no rebuild's flow.
    Vocabulary,
    /// The row vocabulary, and every rebuild held to the module's value flow.
    Flowing,
}

impl Module {
    pub fn verify(&self) -> Result<(), VerifyError> {
        self.verify_with(Clauses::Flowing)
    }

    /// Every clause of [`Module::verify`] but the one a rebuild is held to by the value flow: what a module the frame bound rewrote is held to, its rebuilds verified over the module before it, which its twins keep, since a twin moves no read and adds no reader ([`bound_frames`](crate::bound_frames)).
    pub fn verify_unflowed(&self) -> Result<(), VerifyError> {
        self.verify_with(Clauses::Vocabulary)
    }

    /// The round-boundary subset of [`Module::verify`]: every structural clause, without the row-vocabulary one.
    ///
    /// A round's close leaves scoping, ownership and arities canonical, but the vocabulary clause holds only of the *converged* module: constant folding pushes a decided reply's payload into both arms of its dispatch, so until a later round threads the decided switch and prunes behind it, the dead arm legitimately reads that payload in the other vocabulary — the tag the fold decided is what keeps it honest, and no per-round rewrite is obliged to have cleaned it up yet. `/std/Parse`'s reply dispatches reach this state on every `pure`-fed combinator, so the full check at a round boundary would refuse half the cross-stage corpus that the exit gate admits. The entry and exit verifies keep the full set, so a mismatch that survives convergence is still refused where its premise actually holds.
    pub fn verify_structure(&self) -> Result<(), VerifyError> {
        self.verify_with(Clauses::Structure)
    }

    /// The structural clauses, and the row-vocabulary ones `clauses` asks for.
    fn verify_with(&self, clauses: Clauses) -> Result<(), VerifyError> {
        let entry = self
            .entry()
            .ok_or_else(|| VerifyError("module has no entry function".into()))?;
        self.require_fun(entry, "entry")?;

        let mut returns = BTreeMap::<ContinuationId, FunctionId>::new();
        for (id, function) in self.live_functions() {
            if function.return_cont.index() >= self.continuations().len() {
                return Err(VerifyError(format!(
                    "{id} return continuation {} was not minted by this module",
                    function.return_cont
                )));
            }
            if self.continuation(function.return_cont).is_some() {
                return Err(VerifyError(format!(
                    "{id} return continuation {} also identifies a local continuation",
                    function.return_cont
                )));
            }
            if let Some(previous) = returns.insert(function.return_cont, id) {
                return Err(VerifyError(format!(
                    "{} is the return continuation of both {previous} and {id}",
                    function.return_cont
                )));
            }
            self.require_node(function.body, "function body")?;
            for &param in &function.params {
                self.require_value(param, "function parameter")?;
            }
        }

        for (_, continuation) in self.live_continuations() {
            self.require_node(continuation.body, "continuation body")?;
            for &param in &continuation.params {
                self.require_value(param, "continuation parameter")?;
            }
        }

        let arities = self.return_arities();
        let facts = ReturnFacts {
            owners: &returns,
            arities: &arities,
        };
        let node_owners = self.node_owners()?;
        let mut bound_continuations = BTreeSet::<ContinuationId>::new();
        for (id, function) in self.live_functions() {
            self.verify_function_body(id, function, &facts, &mut bound_continuations)?;
        }
        self.verify_lexical_scopes(entry)?;
        if let Clauses::Vocabulary | Clauses::Flowing = clauses {
            self.verify_rows()?;
        }
        if let Clauses::Flowing = clauses {
            self.verify_rebuilds()?;
        }

        let live_nodes = self.node_ids().collect::<BTreeSet<_>>();
        let owned_nodes = node_owners.keys().copied().collect::<BTreeSet<_>>();
        if live_nodes != owned_nodes {
            return Err(VerifyError(
                "node arena contains an unowned node or an owner references a tombstone".into(),
            ));
        }

        let live_continuations = self.continuation_ids().collect::<BTreeSet<_>>();
        if live_continuations != bound_continuations {
            return Err(VerifyError(
                "local-continuation arena and lexical LetCont bindings disagree".into(),
            ));
        }

        // The recorded fields representations hold: every group names a live continuation and lies inside its parameter list without overlapping a neighbour, so a pass that reshaped a recorded parameter list without maintaining the record fails here rather than silently disagreeing with the split.
        for (continuation, groups) in self.field_groups() {
            let Some(definition) = self.continuation(*continuation) else {
                return Err(VerifyError(format!(
                    "field group records dead continuation {continuation}"
                )));
            };
            let mut end = 0;
            for group in groups {
                if group.width == 0 {
                    return Err(VerifyError(format!(
                        "{continuation} records an empty field group at {}",
                        group.start
                    )));
                }
                if group.start < end {
                    return Err(VerifyError(format!(
                        "{continuation} records overlapping field groups at {}",
                        group.start
                    )));
                }
                end = group.start + group.width;
            }
            if end > definition.params.len() {
                return Err(VerifyError(format!(
                    "{continuation} records a field group past its {} parameters",
                    definition.params.len()
                )));
            }
        }

        Ok(())
    }

    /// The row vocabulary's coherence: every row named by a construction or a read exists, every construction carries exactly its row's width, every read is in range of it — and a read of a value this module visibly constructs is in the vocabulary that construction was minted in.
    ///
    /// This is what the distinct [`ValueExpr::Row`] buys over an annotation on `Tuple`. A row value read at a structural projection, or a construction one slot short of its row, would be a `ref.cast` trap in emitted code far from the pass that caused it; here it is a verifier failure at the boundary that produced it. Padding is the door's job, so a mismatch is always a compiler bug rather than a program's.
    ///
    /// The last clause covers direct operands — a value constructed by a `LetValue` in this module and read by a `TupleGet` or `RowGet` in it — which is every case a pass's own rebuild can produce: `split_returns` rebuilding a resume's `Tuple` for a class returning an `Option` row, read by a `RowGet` that casts `$tuple/2` to the row's final type, would otherwise surface only as a trap far downstream. A value that arrives through a parameter is the emitter's cast to decide.
    ///
    /// A read of the suspension's row is the one the clause leaves alone. The door emits one only in the arm where a row test answered yes, so a construction it visibly reads — a forced description's value, once inlining has made it visible — is one that test answered no for, and the read never runs.
    fn verify_rows(&self) -> Result<(), VerifyError> {
        // What every visible construction built, so a read can be checked against the vocabulary its operand was actually minted in rather than only against the row's own width.
        let mut built = BTreeMap::<ValueId, Option<RowId>>::new();
        for (_, node) in self.live_nodes() {
            if let Node::LetValue { result, value, .. } = node {
                match value {
                    ValueExpr::Row(row, _) | ValueExpr::Rebuilt { row, .. } => {
                        built.insert(*result, Some(*row));
                    }
                    ValueExpr::Tuple(_) => {
                        built.insert(*result, None);
                    }
                    ValueExpr::Literal(_) | ValueExpr::List(_) => {}
                }
            }
        }
        for (_, node) in self.live_nodes() {
            if let Node::LetIntrinsic { op, args, .. } = node
                && let [Atom::Value(operand)] = args.as_slice()
                && let Some(&minted) = built.get(operand)
            {
                let read = match op {
                    Intrinsic::RowGet(row, _) if Some(*row) == self.suspension() => None,
                    Intrinsic::RowGet(row, _) => Some(Some(*row)),
                    Intrinsic::TupleGet(_) => Some(None),
                    _ => None,
                };
                if let Some(read) = read
                    && read != minted
                {
                    return Err(VerifyError(format!(
                        "{operand} was built as {} but is read as {}",
                        match minted {
                            Some(row) => format!("{row}"),
                            None => "a structural tuple".into(),
                        },
                        match read {
                            Some(row) => format!("{row}"),
                            None => "a structural tuple".into(),
                        },
                    )));
                }
            }
        }
        for (_, node) in self.live_nodes() {
            match node {
                Node::LetValue {
                    value: ValueExpr::Row(row, atoms),
                    ..
                } => {
                    let Some(definition) = self.defined_row(*row) else {
                        return Err(VerifyError(format!(
                            "row construction names {row}, which was not minted by this module"
                        )));
                    };
                    if atoms.len() != definition.width() {
                        return Err(VerifyError(format!(
                            "row construction of {row} carries {} slots, but the row is {} wide",
                            atoms.len(),
                            definition.width(),
                        )));
                    }
                }
                Node::LetIntrinsic {
                    op: Intrinsic::IsRow(row),
                    ..
                } if self.defined_row(*row).is_none() => {
                    return Err(VerifyError(format!(
                        "row test names {row}, which was not minted by this module"
                    )));
                }
                Node::LetIntrinsic {
                    op: Intrinsic::RowGet(row, index),
                    ..
                } => {
                    let Some(definition) = self.defined_row(*row) else {
                        return Err(VerifyError(format!(
                            "row read names {row}, which was not minted by this module"
                        )));
                    };
                    if *index >= definition.width() {
                        return Err(VerifyError(format!(
                            "row read of {row} at slot {index}, but the row is {} wide",
                            definition.width(),
                        )));
                    }
                }
                _ => {}
            }
        }
        Ok(())
    }

    /// A rebuild writes into a value nothing else reads: `of` names a value some flow reaching which builds the rebuild's row, or one no flow reaches, its slots are in range and listed once each, in order, and no node a run can reach after the rebuild reads `of`, the rebuilt value going by the rebuild's result from there on, and so does an overwrite of a list. What the value flow cannot see into may be any row, and the emitted rebuild casts `of` to its row, which traps rather than writes where it is another; that nothing outside its function holds `of` is a fact of the whole module, which the tests of the rewrite minting the form hold.
    fn verify_rebuilds(&self) -> Result<(), VerifyError> {
        let mut flow = None;
        for (function, _) in self.live_functions() {
            for node_id in function_nodes(self, function) {
                // An overwrite writes into the list it is handed, which goes by its result from there on.
                if let Some(Node::LetIntrinsic {
                    op: Intrinsic::ListOverwrite,
                    args,
                    next,
                    ..
                }) = self.node(node_id)
                {
                    let Some(Atom::Value(list)) = args.first() else {
                        return Err(VerifyError(format!(
                            "{function} node {node_id} overwrites an operand that is no value"
                        )));
                    };
                    if self.read_after(*list, *next) {
                        return Err(VerifyError(format!(
                            "{function} node {node_id} overwrites {list}, which a run reads after it"
                        )));
                    }
                    continue;
                }
                let Some(Node::LetValue {
                    value: ValueExpr::Rebuilt { of, row, slots },
                    next,
                    ..
                }) = self.node(node_id)
                else {
                    continue;
                };
                let Atom::Value(of) = of else {
                    return Err(VerifyError(format!(
                        "{function} node {node_id} rebuilds an operand that is no value"
                    )));
                };
                let Some(definition) = self.defined_row(*row) else {
                    return Err(VerifyError(format!(
                        "{function} node {node_id} rebuilds as {row}, which was not minted by this module"
                    )));
                };
                let ordered = slots.windows(2).all(|pair| pair[0].0 < pair[1].0);
                if !ordered
                    || slots
                        .last()
                        .is_some_and(|(slot, _)| *slot >= definition.width())
                {
                    return Err(VerifyError(format!(
                        "{function} node {node_id} rebuilds slots of {row} out of order or past its width of {}",
                        definition.width(),
                    )));
                }
                let flow = flow.get_or_insert_with(|| self.value_flow());
                // A value no flow reaches is held by no run, so a rebuild of it stands where no run goes and casts nothing: where every construction of a row was itself rewritten into a rebuild, none is left for the flow to start from.
                if !flow
                    .rows(*of)
                    .is_none_or(|rows| rows.is_nothing() || rows.may_be(*row))
                {
                    return Err(VerifyError(format!(
                        "{function} node {node_id} rebuilds {of} as {row}, which no flow reaching it builds"
                    )));
                }
                if self.read_after(*of, *next) {
                    return Err(VerifyError(format!(
                        "{function} node {node_id} rebuilds {of}, which a run reads after it"
                    )));
                }
            }
        }
        Ok(())
    }

    /// Whether a run can read `value` at `from` or past it before binding it again, inside a function defined on the way among it.
    fn read_after(&self, value: ValueId, from: NodeId) -> bool {
        let mut seen = BTreeSet::new();
        let mut work = vec![from];
        let enter = |target: ContinuationId, work: &mut Vec<NodeId>| {
            if let Some(continuation) = self.continuation(target)
                && !continuation.params.contains(&value)
            {
                work.push(continuation.body);
            }
        };
        while let Some(node_id) = work.pop() {
            if !seen.insert(node_id) {
                continue;
            }
            let node = self.node(node_id).unwrap();
            if names(node, value) {
                return true;
            }
            match node {
                Node::LetValue { result, next, .. } | Node::LetIntrinsic { result, next, .. } => {
                    if *result != value {
                        work.push(*next);
                    }
                }
                Node::LetFun { functions, body } => {
                    if functions
                        .iter()
                        .any(|function| self.function_names(*function, value))
                    {
                        return true;
                    }
                    work.push(*body);
                }
                Node::LetCont { body, .. } => work.push(*body),
                Node::ApplyFun { return_to, .. }
                | Node::Foreign { return_to, .. }
                | Node::Cell { return_to, .. }
                | Node::Box { return_to, .. }
                | Node::Intrinsic { return_to, .. } => enter(*return_to, &mut work),
                Node::ApplyCont(edge) => enter(edge.target, &mut work),
                Node::Switch { cases, default, .. } => {
                    for edge in cases.values().chain(default.as_ref()) {
                        enter(edge.target, &mut work);
                    }
                }
                Node::Halt { .. } | Node::Panic(_) | Node::Unreachable => {}
            }
        }
        false
    }

    /// Whether `function`'s body, or a function defined anywhere within it, reads `value`.
    fn function_names(&self, function: FunctionId, value: ValueId) -> bool {
        function_nodes(self, function).into_iter().any(|node_id| {
            let node = self.node(node_id).unwrap();
            names(node, value)
                || matches!(node, Node::LetFun { functions, .. } if functions.iter().any(|member| self.function_names(*member, value)))
        })
    }

    fn verify_lexical_scopes(&self, entry: FunctionId) -> Result<(), VerifyError> {
        let mut walk = ScopeVerifier {
            bound_functions: BTreeSet::from([entry]),
            function_work: vec![(entry, InScope::default(), InScope::of(entry))],
            ..ScopeVerifier::default()
        };
        let mut visited_nodes = BTreeSet::new();
        let twinned = self.twinned();

        while !walk.function_work.is_empty() || !walk.node_work.is_empty() {
            while let Some((function, values, mut functions)) = walk.function_work.pop() {
                // A twin names what its function's own body defines, wherever in it.
                if let Some(stood) = twinned.of.get(&function) {
                    functions.extend(self.defined_within(*stood));
                }
                let stood = twinned.within.get(&function).copied();
                walk.admit(
                    self.function_scope(function, values, functions),
                    function,
                    stood,
                )?;
            }

            let Some((owner, node_id, values, functions, continuations)) = walk.node_work.pop()
            else {
                continue;
            };
            if !visited_nodes.insert(node_id) {
                continue;
            }
            let owner = owner.expect("a verification task names the function it walks");
            let node = self.node(node_id).unwrap();
            for atom in atoms(node) {
                match atom {
                    Atom::Value(value) if !values.contains(value) => {
                        return Err(VerifyError(format!(
                            "{owner} node {node_id} uses out-of-scope {value}"
                        )));
                    }
                    Atom::Fun(function) if !functions.contains(function) => {
                        return Err(VerifyError(format!(
                            "{owner} node {node_id} uses out-of-scope {function}"
                        )));
                    }
                    Atom::Value(_) | Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => {}
                }
            }
            if let Node::ApplyFun { callee, .. } = node {
                match callee {
                    Callee::Known(function) if !functions.contains(function) => {
                        return Err(VerifyError(format!(
                            "{owner} node {node_id} calls out-of-scope {function}"
                        )));
                    }
                    Callee::Closure(value) if !values.contains(value) => {
                        return Err(VerifyError(format!(
                            "{owner} node {node_id} calls out-of-scope {value}"
                        )));
                    }
                    Callee::Known(_) | Callee::Closure(_) => {}
                }
            }

            let stood = twinned.within.get(&owner).copied();
            walk.admit(
                self.scope_step(Some(owner), node, values, functions, continuations),
                owner,
                stood,
            )?;
        }

        let live_functions = self.function_ids().collect::<BTreeSet<_>>();
        if live_functions != walk.bound_functions {
            return Err(VerifyError(
                "function arena and lexical function bindings disagree".into(),
            ));
        }
        for (value, stood) in &walk.bound_again {
            if let Some(binder) = walk.bound_values.get(value)
                && binder != stood
            {
                return Err(VerifyError(format!(
                    "{value} is bound in {binder} and again in the twin of {stood}"
                )));
            }
        }
        let live_values = self.value_ids().collect::<BTreeSet<_>>();
        let bound_values = walk
            .bound_values
            .keys()
            .chain(walk.bound_again.keys())
            .copied()
            .collect::<BTreeSet<_>>();
        if live_values != bound_values {
            return Err(VerifyError(
                "value arena and lexical value bindings disagree".into(),
            ));
        }
        Ok(())
    }

    /// The twins the frame bound recorded, each with the functions defined within it ([`Twinned`]). A module no frame bound rewrote has none.
    fn twinned(&self) -> Twinned {
        let mut twinned = Twinned::default();
        for (function, _) in self.live_functions() {
            let Some(twin) = self.twin(function) else {
                continue;
            };
            if self.function(twin).is_none() {
                continue;
            }
            twinned.of.insert(twin, function);
            let mut work = vec![twin];
            while let Some(within) = work.pop() {
                twinned.within.insert(within, function);
                work.extend(self.defined_within(within));
            }
        }
        twinned
    }

    /// The functions the groups of `function`'s own body bind.
    fn defined_within(&self, function: FunctionId) -> Vec<FunctionId> {
        function_nodes(self, function)
            .into_iter()
            .filter_map(|node| match self.node(node) {
                Some(Node::LetFun { functions, .. }) => Some(functions.clone()),
                _ => None,
            })
            .flatten()
            .collect()
    }

    /// The functions each function's body may name, and each continuation's, as the [`Scopes`] it starts, by the rule [`Self::scope_step`] states and [`Self::verify_lexical_scopes`] enforces: a function's own `LetFun` group, every group enclosing it, and every group bound *before* it along the chain from the entry; a continuation's, those in scope where its `LetCont` binds it, which take in the groups its function's body binds before it, and beside them the values in scope there. Recorded rather than checked, so a pass forwarding a function reference or a value into a body can ask whether that body may legally name it.
    ///
    /// A function or continuation the walk does not reach is absent rather than empty, and the caller decides what to answer for it. This runs mid-round, where the module is transiently unscoped by design and only a round boundary promises a walk from the entry reaches every live function.
    pub(crate) fn scope_walk(&self) -> Scopes {
        let mut scopes = Scopes::default();
        let Some(entry) = self.entry() else {
            return scopes;
        };
        let mut walk = ScopeVerifier {
            function_work: vec![(entry, InScope::default(), InScope::of(entry))],
            ..ScopeVerifier::default()
        };
        let mut visited_nodes = BTreeSet::new();

        while !walk.function_work.is_empty() || !walk.node_work.is_empty() {
            while let Some((function, values, functions)) = walk.function_work.pop() {
                scopes.functions.insert(function, functions.clone());
                let step = self.function_scope(function, values, functions);
                walk.queue(step.tasks);
            }

            let Some((_, node_id, values, functions, continuations)) = walk.node_work.pop() else {
                continue;
            };
            if !visited_nodes.insert(node_id) {
                continue;
            }
            let Some(node) = self.node(node_id) else {
                continue;
            };
            if let Node::LetCont {
                continuations: members,
                ..
            } = node
            {
                for member in members {
                    scopes.continuations.insert(*member, functions.clone());
                    scopes.continuation_values.insert(*member, values.clone());
                }
            }
            let step = self.scope_step(None, node, values, functions, continuations);
            walk.queue(step.tasks);
        }
        scopes
    }

    /// The scope a function's own body sees: its parameters join the values it inherits, and no continuation crosses the boundary.
    fn function_scope(
        &self,
        function: FunctionId,
        mut values: InScope<ValueId>,
        functions: InScope<FunctionId>,
    ) -> ScopeStep {
        let definition = self.function(function).unwrap();
        let mut step = ScopeStep::default();
        for value in &definition.params {
            step.values.push(ScopeBinding {
                value: *value,
                noun: "function parameter",
            });
            values.insert(*value);
        }
        step.tasks.push(ScopeTask::Node {
            owner: Some(function),
            node: definition.body,
            values,
            functions,
            continuations: InScope::default(),
        });
        step
    }

    /// What `node` binds, and the regions below it with the scope each one sees.
    ///
    /// This is the single statement of the lexical scoping rules, which [`Self::verify_lexical_scopes`] enforces.
    fn scope_step(
        &self,
        owner: Option<FunctionId>,
        node: &Node,
        values: InScope<ValueId>,
        functions: InScope<FunctionId>,
        continuations: InScope<ContinuationId>,
    ) -> ScopeStep {
        let mut step = ScopeStep::default();
        match node {
            Node::LetValue { result, next, .. } | Node::LetIntrinsic { result, next, .. } => {
                step.values.push(ScopeBinding {
                    value: *result,
                    noun: "node result",
                });
                let mut inner = values;
                inner.insert(*result);
                step.tasks.push(ScopeTask::Node {
                    owner,
                    node: *next,
                    values: inner,
                    functions,
                    continuations,
                });
            }
            Node::LetFun {
                functions: members,
                body,
            } => {
                let mut inner = functions;
                for function in members {
                    step.functions.push(*function);
                    inner.insert(*function);
                }
                for function in members.iter().rev() {
                    step.tasks.push(ScopeTask::Function {
                        function: *function,
                        values: values.clone(),
                        functions: inner.clone(),
                    });
                }
                step.tasks.push(ScopeTask::Node {
                    owner,
                    node: *body,
                    values,
                    functions: inner,
                    continuations,
                });
            }
            Node::LetCont {
                continuations: members,
                body,
            } => {
                let mut inner = continuations;
                inner.extend(members.iter().copied());
                for continuation in members.iter().rev() {
                    // `verify_node` has already rejected a `LetCont` naming a missing member, so the walk may read it.
                    let definition = self.continuation(*continuation).unwrap();
                    let mut continuation_values = values.clone();
                    for value in &definition.params {
                        step.values.push(ScopeBinding {
                            value: *value,
                            noun: "continuation parameter",
                        });
                        continuation_values.insert(*value);
                    }
                    step.tasks.push(ScopeTask::Node {
                        owner,
                        node: definition.body,
                        values: continuation_values,
                        functions: functions.clone(),
                        continuations: inner.clone(),
                    });
                }
                step.tasks.push(ScopeTask::Node {
                    owner,
                    node: *body,
                    values,
                    functions,
                    continuations: inner,
                });
            }
            Node::ApplyFun { .. }
            | Node::ApplyCont(_)
            | Node::Switch { .. }
            | Node::Foreign { .. }
            | Node::Cell { .. }
            | Node::Box { .. }
            | Node::Intrinsic { .. }
            | Node::Halt { .. }
            | Node::Panic(_)
            | Node::Unreachable => {}
        }
        step
    }

    /// The function each node belongs to, where every node a function's body reaches has exactly one structural parent: a `next`, a `body`, or a continuation's, in one function. The one statement of that rule, read by [`Module::verify`] and by the pass that rests on it between verifications, scoped CSE.
    ///
    /// A node reached twice is a region that runs on two paths while binding its values once, which the scope check cannot see, since it admits the bindings on whichever path reached it first. It is also what a nesting printer would duplicate. A link to a node the arena does not hold is recorded and not followed: it is the verifier's to refuse, by the reference.
    pub(crate) fn node_owners(&self) -> Result<BTreeMap<NodeId, FunctionId>, VerifyError> {
        let mut owners = BTreeMap::<NodeId, FunctionId>::new();
        for (owner, function) in self.live_functions() {
            let mut work = vec![function.body];
            while let Some(id) = work.pop() {
                match owners.insert(id, owner) {
                    Some(previous) if previous == owner => {
                        return Err(VerifyError(format!(
                            "{id} is reached from more than one place in {owner}"
                        )));
                    }
                    Some(previous) => {
                        return Err(VerifyError(format!(
                            "{id} is owned by both {previous} and {owner}"
                        )));
                    }
                    None => {}
                }
                match self.node(id) {
                    Some(Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. }) => {
                        work.push(*next);
                    }
                    Some(Node::LetFun { body, .. }) => work.push(*body),
                    Some(Node::LetCont {
                        continuations,
                        body,
                    }) => {
                        work.push(*body);
                        work.extend(
                            continuations
                                .iter()
                                .rev()
                                .filter_map(|continuation| self.continuation(*continuation))
                                .map(|continuation| continuation.body),
                        );
                    }
                    Some(
                        Node::ApplyFun { .. }
                        | Node::ApplyCont(_)
                        | Node::Switch { .. }
                        | Node::Foreign { .. }
                        | Node::Cell { .. }
                        | Node::Box { .. }
                        | Node::Intrinsic { .. }
                        | Node::Halt { .. }
                        | Node::Panic(_)
                        | Node::Unreachable,
                    )
                    | None => {}
                }
            }
        }

        Ok(owners)
    }

    /// One function's body, each node checked under the continuations in scope at it. Every node is reached once ([`Module::node_owners`]), so the walk keeps no record of where it has been.
    fn verify_function_body(
        &self,
        owner: FunctionId,
        function: &Function,
        facts: &ReturnFacts<'_>,
        bound_continuations: &mut BTreeSet<ContinuationId>,
    ) -> Result<(), VerifyError> {
        let mut work = vec![(function.body, InScope::<ContinuationId>::default())];

        while let Some((id, scope)) = work.pop() {
            let node = self
                .node(id)
                .ok_or_else(|| VerifyError(format!("function body references missing {id}")))?;
            self.verify_node(owner, function.return_cont, facts, &scope, id, node)?;

            match node {
                Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => {
                    work.push((*next, scope));
                }
                Node::LetFun { body, .. } => {
                    work.push((*body, scope));
                }
                Node::LetCont {
                    continuations,
                    body,
                } => {
                    let mut inner = scope;
                    for &continuation in continuations {
                        if facts.owners.contains_key(&continuation) {
                            return Err(VerifyError(format!(
                                "return ID {continuation} cannot be bound as a local continuation"
                            )));
                        }
                        self.require_cont(continuation, "LetCont member")?;
                        if !bound_continuations.insert(continuation) {
                            return Err(VerifyError(format!(
                                "local continuation {continuation} is bound more than once"
                            )));
                        }
                        inner.insert(continuation);
                    }
                    work.push((*body, inner.clone()));
                    for &continuation in continuations.iter().rev() {
                        work.push((self.continuation(continuation).unwrap().body, inner.clone()));
                    }
                }
                Node::ApplyFun { .. }
                | Node::ApplyCont(_)
                | Node::Switch { .. }
                | Node::Foreign { .. }
                | Node::Cell { .. }
                | Node::Box { .. }
                | Node::Intrinsic { .. }
                | Node::Halt { .. }
                | Node::Panic(_)
                | Node::Unreachable => {}
            }
        }
        Ok(())
    }

    fn verify_node(
        &self,
        current_function: FunctionId,
        return_cont: ContinuationId,
        facts: &ReturnFacts<'_>,
        scope: &InScope<ContinuationId>,
        id: NodeId,
        node: &Node,
    ) -> Result<(), VerifyError> {
        match node {
            Node::LetValue { result, next, .. } => {
                self.require_value(*result, "let-value result")?;
                self.require_node(*next, "let-value successor")?;
            }
            Node::LetIntrinsic {
                result,
                op,
                args,
                next,
            } => {
                self.require_value(*result, "let-intrinsic result")?;
                self.require_node(*next, "let-intrinsic successor")?;
                if args.len() != op.arity() {
                    return Err(VerifyError(format!(
                        "{id} intrinsic {op:?} expects {} operands, got {}",
                        op.arity(),
                        args.len()
                    )));
                }
            }
            Node::LetFun { functions, body } => {
                for &function in functions {
                    self.require_fun(function, "let-fun member")?;
                }
                self.require_node(*body, "let-fun body")?;
            }
            Node::LetCont {
                continuations,
                body,
            } => {
                for &continuation in continuations {
                    self.require_cont(continuation, "let-cont member")?;
                }
                self.require_node(*body, "let-cont body")?;
            }
            Node::ApplyFun {
                callee,
                args,
                return_to,
            } => {
                match callee {
                    Callee::Known(function) => {
                        self.require_fun(*function, "known callee")?;
                        let arity = self.function(*function).unwrap().params.len();
                        if arity != args.len() {
                            return Err(VerifyError(format!(
                                "{id} calls {function} with {} arguments; expected {arity}",
                                args.len()
                            )));
                        }
                    }
                    Callee::Closure(value) => self.require_value(*value, "closure callee")?,
                }
                // A closure is reached through the shared type of its arity, which carries one result whatever the function behind it returns.
                let results = match callee {
                    Callee::Known(function) => facts.arity(*function),
                    Callee::Closure(_) => 1,
                };
                let params = self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )?;
                if params != results {
                    return Err(VerifyError(format!(
                        "{id} user call return continuation {return_to} accepts {params} values, callee returns {results}"
                    )));
                }
            }
            Node::ApplyCont(edge) => {
                self.verify_edge(current_function, return_cont, facts, scope, id, edge)?
            }
            Node::Switch { cases, default, .. } => {
                for edge in cases.values() {
                    self.verify_edge(current_function, return_cont, facts, scope, id, edge)?;
                }
                if let Some(edge) = default {
                    self.verify_edge(current_function, return_cont, facts, scope, id, edge)?;
                }
            }
            Node::Foreign {
                function,
                args,
                return_to,
            } => {
                if args.len() != function.signature().imported_params().len() {
                    return Err(VerifyError(format!(
                        "{id} foreign call expects {} operands, got {}",
                        function.signature().imported_params().len(),
                        args.len()
                    )));
                }
                if function.diverges() {
                    return Err(VerifyError(format!(
                        "{id} returns through {}, which does not return",
                        function.name()
                    )));
                }
                let results = function.signature().imported_results().len();
                let params = self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )?;
                if results != params {
                    return Err(VerifyError(format!(
                        "{id} foreign return continuation expects {params} values, call returns {results}"
                    )));
                }
            }
            Node::Cell {
                op,
                args,
                return_to,
            } => {
                if args.len() != op.operand_arity() {
                    return Err(VerifyError(format!(
                        "{id} cell {op:?} expects {} operands, got {}",
                        op.operand_arity(),
                        args.len()
                    )));
                }
                if self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )? != op.result_arity()
                {
                    return Err(VerifyError(format!(
                        "{id} cell {op:?} continuation arity mismatch"
                    )));
                }
            }
            Node::Box {
                op,
                args,
                return_to,
            } => {
                if args.len() != op.operand_arity() {
                    return Err(VerifyError(format!(
                        "{id} box {op:?} expects {} operands, got {}",
                        op.operand_arity(),
                        args.len()
                    )));
                }
                if self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )? != op.result_arity()
                {
                    return Err(VerifyError(format!(
                        "{id} box {op:?} continuation arity mismatch"
                    )));
                }
            }
            Node::Intrinsic {
                op: IntrinsicCall::ListMap,
                args,
                return_to,
            } => {
                if args.len() != 2 {
                    return Err(VerifyError(format!(
                        "{id} ListMap expects two operands, got {}",
                        args.len()
                    )));
                }
                if self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )? != 1
                {
                    return Err(VerifyError(format!(
                        "{id} ListMap continuation must accept one value"
                    )));
                }
            }
            Node::Intrinsic {
                op: IntrinsicCall::HeapApply,
                args,
                return_to,
            } => {
                if args.len() < 2 {
                    return Err(VerifyError(format!(
                        "{id} HeapApply expects a closure and a continuation, got {} operands",
                        args.len()
                    )));
                }
                if let Atom::Literal(_) | Atom::Filler = args[0] {
                    return Err(VerifyError(format!(
                        "{id} HeapApply's closure is a value or a function, not {:?}",
                        args[0]
                    )));
                }
                if self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )? != 1
                {
                    return Err(VerifyError(format!(
                        "{id} HeapApply continuation must accept one value"
                    )));
                }
            }
            Node::Intrinsic {
                op: op @ (IntrinsicCall::FrameEnter { .. } | IntrinsicCall::FrameLeave { .. }),
                args,
                return_to,
            } => {
                if !args.is_empty() {
                    return Err(VerifyError(format!(
                        "{id} {op:?} takes no operand, got {}",
                        args.len()
                    )));
                }
                if self.continuation_arity(
                    current_function,
                    return_cont,
                    facts,
                    scope,
                    *return_to,
                )? != op.result_arity()
                {
                    return Err(VerifyError(format!(
                        "{id} {op:?} continuation must accept {} values",
                        op.result_arity()
                    )));
                }
            }
            Node::Halt { function, args } => {
                if !function.diverges() {
                    return Err(VerifyError(format!(
                        "{id} halts through {}, which returns",
                        function.name()
                    )));
                }
                if args.len() != function.signature().imported_params().len() {
                    return Err(VerifyError(format!(
                        "{id} halting call expects {} operands, got {}",
                        function.signature().imported_params().len(),
                        args.len()
                    )));
                }
            }
            Node::Panic(Panic::Cycle(Some(member)))
                if self.members().get(member.index()).is_none() =>
            {
                return Err(VerifyError(format!(
                    "{id} names the member {member}, which the module holds no name for"
                )));
            }
            Node::Panic(_) | Node::Unreachable => {}
        }

        for atom in atoms(node) {
            match atom {
                // Naming the referencing statement turns a dangling-operand refusal from a value id into a site: which node, and — through its spelled form — which rewrite left it behind. Spelled only for a refusal, since a statement of n operands spelled at each is the square of its width.
                Atom::Value(value) if self.value(*value).is_none() => {
                    return Err(VerifyError(format!(
                        "statement {id} ({node:?}) operand references missing {value}"
                    )));
                }
                Atom::Value(_) => {}
                Atom::Fun(function) => self.require_fun(*function, "function atom")?,
                Atom::Literal(_) | Atom::Filler => {}
            }
        }
        Ok(())
    }

    /// Check one transfer's argument count against its target's. A return edge is covered by the same rule: a transfer to the enclosing function's own return continuation carries its return arity, read off [`Module::return_arities`] — so an edge that disagrees with its siblings is reported here rather than reaching the emitter.
    fn verify_edge(
        &self,
        function: FunctionId,
        return_cont: ContinuationId,
        facts: &ReturnFacts<'_>,
        scope: &InScope<ContinuationId>,
        owner: NodeId,
        edge: &Edge,
    ) -> Result<(), VerifyError> {
        let arity = self.continuation_arity(function, return_cont, facts, scope, edge.target)?;
        if arity != edge.args.len() {
            return Err(VerifyError(format!(
                "{owner} edge to {} carries {} arguments; expected {arity}",
                edge.target,
                edge.args.len()
            )));
        }
        Ok(())
    }

    /// How many values a transfer to `target` carries; a transfer to the enclosing function's own return continuation carries its return.
    fn continuation_arity(
        &self,
        function: FunctionId,
        return_cont: ContinuationId,
        facts: &ReturnFacts<'_>,
        scope: &InScope<ContinuationId>,
        target: ContinuationId,
    ) -> Result<usize, VerifyError> {
        if target == return_cont {
            return Ok(facts.arity(function));
        }
        if let Some(owner) = facts.owners.get(&target) {
            return Err(VerifyError(format!(
                "{function} references {owner}'s return continuation {target}"
            )));
        }
        if !scope.contains(&target) {
            return Err(VerifyError(format!(
                "{function} references undefined or out-of-scope continuation {target}"
            )));
        }
        self.continuation(target)
            .map(|continuation| continuation.params.len())
            .ok_or_else(|| VerifyError(format!("undefined non-return continuation {target}")))
    }

    fn require_node(&self, id: NodeId, what: &str) -> Result<(), VerifyError> {
        self.node(id)
            .map(|_| ())
            .ok_or_else(|| VerifyError(format!("{what} references missing {id}")))
    }

    fn require_value(&self, id: ValueId, what: &str) -> Result<(), VerifyError> {
        self.value(id)
            .map(|_| ())
            .ok_or_else(|| VerifyError(format!("{what} references missing {id}")))
    }

    fn require_fun(&self, id: FunctionId, what: &str) -> Result<(), VerifyError> {
        self.function(id)
            .map(|_| ())
            .ok_or_else(|| VerifyError(format!("{what} references missing {id}")))
    }

    fn require_cont(&self, id: ContinuationId, what: &str) -> Result<(), VerifyError> {
        self.continuation(id)
            .map(|_| ())
            .ok_or_else(|| VerifyError(format!("{what} references missing {id}")))
    }
}

/// Whether `node` reads `value`, as an operand or as the closure it calls.
fn names(node: &Node, value: ValueId) -> bool {
    atoms(node).contains(&&Atom::Value(value))
        || matches!(node, Node::ApplyFun { callee: Callee::Closure(closure), .. } if *closure == value)
}
