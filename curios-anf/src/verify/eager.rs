//! What an initializer evaluates, and what it performs — the two rules a knot forced by need rests on.
//!
//! A member is computed the first time something reads it, so the order members are written in decides nothing; what no forcing can satisfy is an initializer that evaluates *itself*, directly or through the functions it applies, which is a cycle in the graph of what each initializer reads. And forcing later, or never, is unobservable only if an initializer performs no effect, so one that reaches a host call, a cell, a box, or an exit is refused — a trap or divergence it only delays, which is what by need means, and those are admitted. Both facts are read the same way: an initializer that applies a function directly evaluates that function's body, so what the body reads and performs is the initializer's, and so is what a function the body applies reads and performs, and so on. Each function reachable that way is summarized once, to a fixed point, as what its eager region *reads*, what it *performs*, and which *values* it applies. A read of what the region binds itself is left out, since each call binds its own: a function whose local value calls it again reads another value there, never the one being computed, which only a function bound beside it can name. An applied value that is one of the function's own parameters names the argument a caller hands there; one the function captures names a value of the scope that binds it, and propagates up to that scope. That is what makes a higher-order combinator legible: `List/fold(xs, zero, step)` applies its `step` — through the `go` it nests, which captures `step` and applies it — so a function atom handed there contributes its reads to the initializer, while `Parse/bind(p, f)` only stores `f` inside the parser it builds, so the same atom there contributes nothing. That is the line between the corpus's parser knots and a fold over a member that reads itself.
//!
//! What the summary cannot see, it treats as dormant — the same line [`check_atom_at`](super::Verifier::check_atom_at) draws for a function the initializer merely constructs. A callee bound in its own region by anything but an alias is a closure whose function is unknown: a projected field, a returned closure, a cell's contents. Before optimization every `!` is one — `Monad/bind(witness)` projects the method and the initializer applies it — so refusing the opaque case would refuse every monadic initializer in `/std`, and admitting it is what keeps a parser knot legal. The gap that leaves is a cycle or an effect reached only through such a closure — `Parse/run(p, input)` with `p` built over the member being initialized — which forcing then meets at runtime, as the trap on a member read while its own initializer runs; closing it needs flow through products and returns, which is a closure analysis this is not. Reads and effects carry the callee they were composed through, so a refusal names the call.

#[cfg(test)]
mod tests;

use {
    super::{
        Atom, BlockId, CycleCall, CycleStep, Function, FunctionId, Intrinsic, Module, Rhs,
        Statement, ValueId, VerifyError,
    },
    crate::{Interface, LocalBehavior, RecValue, Role, Semantics, Terminator, control_blocks},
    curios_common::strongly_connected,
    std::collections::{BTreeMap, BTreeSet},
};

/// What evaluating a region does to a knot under construction: the values it reads — its own operands, and those of everything it applies, each composed read tagged with the callee it came through, less what the region binds — the effect it performs, if any, tagged the same way, and the values it applies that it does not bind itself: its parameters, or values it captures.
#[derive(Clone, PartialEq, Eq, Default)]
struct Evaluation {
    direct: BTreeSet<ValueId>,
    composed: BTreeMap<ValueId, FunctionId>,
    effect: Option<Option<FunctionId>>,
    applies: BTreeSet<ValueId>,
}

/// Whether a behaviour is one forcing cannot move: a host call, a read or a write of a cell or a box, or an exit. A trap and divergence are only delayed by forcing later, and never happen if nothing forces — which is what the language means by a recursive value.
fn performs(behavior: &LocalBehavior) -> bool {
    let observable = behavior.observable;
    observable.host_effect || observable.state_read || observable.state_write || observable.may_exit
}

/// Check one group's computed members: no initializer evaluates itself, and none performs an effect.
///
/// A member whose initializer reads it is refused whether or not anything else reads it: the language refuses a value that mentions itself outside a lambda, read or not, and what else reads a member is the whole program's to know, which a fragment is not.
pub fn check_group(
    module: &Module,
    summaries: &mut Summaries<'_>,
    values: &[RecValue],
) -> Result<(), VerifyError> {
    let computed: Vec<ValueId> = values.iter().map(|member| member.value).collect();
    // Each member's evaluation edges to the members it reads, with the callee a read came through.
    let mut evaluates: Vec<BTreeMap<usize, Option<FunctionId>>> = Vec::with_capacity(values.len());
    for member in values {
        let evaluation = summaries.initializer(module, member.init);
        if let Some(through) = evaluation.effect {
            return Err(VerifyError::InitializerPerformsEffect {
                member: value_name(module, member.value),
                value: member.value,
                through: through.map(|callee| CycleCall {
                    function: callee,
                    name: function_name(module, callee),
                }),
            });
        }
        let mut edges = BTreeMap::new();
        for (value, callee) in evaluation.composed {
            if let Some(position) = computed.iter().position(|&member| member == value) {
                edges.entry(position).or_insert(Some(callee));
            }
        }
        for value in evaluation.direct {
            let Some(position) = computed.iter().position(|&member| member == value) else {
                continue;
            };
            edges.entry(position).or_insert(None);
        }
        evaluates.push(edges);
    }

    // A cycle in that graph is an initializer evaluating itself: refuse it, naming the path.
    let mut state = vec![Visit::Unseen; values.len()];
    let mut path = Vec::new();
    for start in 0..values.len() {
        if let Some(cycle) = cycle_from(start, &evaluates, &mut state, &mut path) {
            let steps = cycle
                .windows(2)
                .map(|window| {
                    let (from, to) = (window[0], window[1]);
                    CycleStep {
                        member: value_name(module, computed[from]),
                        value: computed[from],
                        through: evaluates[from][&to].map(|callee| CycleCall {
                            function: callee,
                            name: function_name(module, callee),
                        }),
                    }
                })
                .collect();
            return Err(VerifyError::EvaluationCycle { steps });
        }
    }
    Ok(())
}

/// What applying each of `functions` does, as a module that imports it is told: whether it performs, and which of its parameters it applies. All are read off one table, a function several of them reach being summarized once.
///
/// What each reads is left out. A value it reads is one its own module binds, and no initializer of another module is among those, a declaration being erased after everything it names.
pub fn interfaces(
    module: &Module,
    functions: impl IntoIterator<Item = FunctionId>,
) -> BTreeMap<FunctionId, Interface> {
    // Every arm is read, where a group's check reads the one a known constructor takes: what is told of a function holds whichever arm its caller's call takes.
    let constructed = Constructed::default();
    let mut summaries = Summaries::new(&constructed);
    let functions = functions.into_iter().collect::<Vec<_>>();
    summaries.settle(module, functions.iter().copied());

    let mut answers = Answers::new();
    functions
        .into_iter()
        .map(|function| {
            let summary = &summaries.functions[&function];
            let interface = Interface {
                answers: answered(module, function, &mut answers),
                performs: summary.effect.is_some(),
                applies: params(module, function)
                    .iter()
                    .enumerate()
                    .filter(|(_, param)| summary.applies.contains(param))
                    .map(|(position, _)| position as u32)
                    .collect(),
            };

            (function, interface)
        })
        .collect()
}

/// The summary an imported function stands under: what its interface says of it, over the stub's own parameters. Its stub body says nothing, and is never read.
fn imported(module: &Module, function: FunctionId, interface: &Interface) -> Evaluation {
    let params = params(module, function);

    Evaluation {
        effect: interface.performs.then_some(None),
        applies: interface
            .applies
            .iter()
            .filter_map(|&position| params.get(position as usize).copied())
            .collect(),
        ..Evaluation::default()
    }
}

/// Whether `function` is a description's performance, which no evaluation it is handed to runs: an `Io` is forced by a performance, by the machinery that runs one and by the entry alone, and an initializer applies none of them, so what takes one there holds it, hands it on or drops it. An imported one is told by its interface, since a function that performs is a description's, save one that applies a description in an arm no run takes.
fn is_description(module: &Module, function: FunctionId) -> bool {
    match module.imported(function) {
        Some(interface) => interface.performs,
        None => module
            .function(function)
            .is_some_and(|definition| definition.role == Role::Performance),
    }
}

/// `function` as the module holds it: the structure is checked before a recursion is read.
fn definition(module: &Module, function: FunctionId) -> &Function {
    module
        .function(function)
        .unwrap_or_else(|| panic!("{function} is live in the module whose recursion is read"))
}

/// The parameters of `function`.
fn params(module: &Module, function: FunctionId) -> &[ValueId] {
    &definition(module, function).params
}

/// The functions the region at `block` names, in any arm and in any nested member's initializer: every one evaluating it may ask a summary of, since what it applies is an atom it writes, an argument or an alias of one.
fn named(module: &Module, block: BlockId) -> BTreeSet<FunctionId> {
    control_blocks(module, block)
        .into_iter()
        .filter_map(|block| module.block(block))
        .flat_map(|block| &block.statements)
        .filter_map(|&statement| match module.statement(statement) {
            Some(Statement::Let { rhs, .. }) => Some(rhs.operands()),
            _ => None,
        })
        .flatten()
        .filter_map(|atom| match atom {
            Atom::Function(function) => Some(function),
            Atom::Value(_) | Atom::Constant(_) => None,
        })
        .collect()
}

/// A member by the name its source gave it, which is how a refusal a program earns calls it. One the source never named falls back to its id, so the refusal still says which.
fn value_name(module: &Module, id: ValueId) -> String {
    module
        .value(id)
        .and_then(|definition| definition.debug_name.clone())
        .unwrap_or_else(|| id.to_string())
}

/// A callee by its source name, falling back to its id the same way.
fn function_name(module: &Module, id: FunctionId) -> String {
    module
        .function(id)
        .and_then(|definition| definition.debug_name.clone())
        .unwrap_or_else(|| id.to_string())
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Visit {
    Unseen,
    Open,
    Done,
}

/// Depth-first from `start`; on a back edge, the cycle as the path from its target back round to it.
fn cycle_from(
    start: usize,
    evaluates: &[BTreeMap<usize, Option<FunctionId>>],
    state: &mut [Visit],
    path: &mut Vec<usize>,
) -> Option<Vec<usize>> {
    if state[start] == Visit::Done {
        return None;
    }
    state[start] = Visit::Open;
    path.push(start);
    for &next in evaluates[start].keys() {
        match state[next] {
            Visit::Open => {
                let from = path
                    .iter()
                    .position(|&member| member == next)
                    .expect("an open node is on the path");
                let mut cycle = path[from..].to_vec();
                cycle.push(next);
                return Some(cycle);
            }
            Visit::Unseen => {
                if let Some(cycle) = cycle_from(next, evaluates, state, path) {
                    return Some(cycle);
                }
            }
            Visit::Done => {}
        }
    }
    path.pop();
    state[start] = Visit::Done;
    None
}

/// What each function a region may apply does when it is applied, over one module and one reading of its arms.
///
/// A function is summarized once every function it names is, so its body is read once; only functions that reach each other are summarized together, each from the bottom, and one of them is read again where a function it names has grown. The lattice is finite — reads and applied values over the module's values — and a body read against larger summaries answers a larger one, so what they settle at does not depend on the order they are read in. The callee a read is tagged with is the first its last reading meets, and no other summary reads it.
pub struct Summaries<'c> {
    /// What the module's bindings construct, which decides the arm a match takes.
    constructed: &'c Constructed,
    functions: BTreeMap<FunctionId, Evaluation>,
}

/// The blocks of `rhs` its evaluation may run: every one, save a match on a value of a known constructor ([`Constructed`]), which takes that constructor's arm, or its default where no arm names it, and runs no other.
fn taken(module: &Module, rhs: &Rhs, scope: &Scope<'_>, constructed: &Constructed) -> Vec<BlockId> {
    if let Rhs::MatchVariant {
        family,
        scrutinee,
        arms,
        default,
    } = rhs
        && let Atom::Value(value) = scope.resolve(*scrutinee)
        && let Some(&position) = constructed.values.get(&value)
        && let Some(constructor) = usize::try_from(position)
            .ok()
            .and_then(|position| module.constructor_at(*family, position))
    {
        return match arms.iter().find(|arm| arm.constructor == constructor) {
            Some(arm) => vec![arm.block],
            None => default.iter().copied().collect(),
        };
    }
    rhs.sub_blocks()
}

/// What each function asked so far answers ([`answered`]), over one module: a function returns one binding whoever asks, so it is followed once.
type Answers = BTreeMap<FunctionId, Option<u32>>;

/// The position, within its family, of the constructor each value of a module is bound to, where its binding settles one: a construction, an alias of such a value, or a call of a function at every parameter that answers one ([`answered`]). Read once a module, before any group is checked.
#[derive(Default)]
pub struct Constructed {
    values: BTreeMap<ValueId, u32>,
}

impl Constructed {
    /// The constructors `module`'s bindings settle, each found once every binding it is read through is.
    pub fn of(module: &Module) -> Self {
        let mut values = BTreeMap::new();
        let mut answers = Answers::new();
        loop {
            let known = values.len();
            for statement in module.statements().iter().flatten() {
                let Statement::Let { result, rhs } = statement else {
                    continue;
                };
                if values.contains_key(result) {
                    continue;
                }
                let position = match rhs {
                    Rhs::Alias(Atom::Value(value)) => values.get(value).copied(),
                    rhs => constructs(module, rhs, &mut answers),
                };
                if let Some(position) = position {
                    values.insert(*result, position);
                }
            }
            if values.len() == known {
                return Self { values };
            }
        }
    }
}

/// The position of the constructor `rhs` answers, where it is a construction or a call at every parameter of a function that answers one.
fn constructs(module: &Module, rhs: &Rhs, answers: &mut Answers) -> Option<u32> {
    match called(module, rhs) {
        Some(function) => answered(module, function, answers),
        None => constructed(module, rhs),
    }
}

/// The position of the constructor `rhs` builds, where it is a construction.
fn constructed(module: &Module, rhs: &Rhs) -> Option<u32> {
    let Rhs::Construct { constructor, .. } = rhs else {
        return None;
    };

    module
        .constructor_position(*constructor)
        .and_then(|position| u32::try_from(position).ok())
}

/// The function `rhs` calls, where it is a call at every parameter.
fn called(module: &Module, rhs: &Rhs) -> Option<FunctionId> {
    match rhs {
        Rhs::Apply {
            callee: Atom::Function(function),
            arguments,
        } if module
            .function(*function)
            .is_some_and(|definition| definition.params.len() == arguments.len()) =>
        {
            Some(*function)
        }
        _ => None,
    }
}

/// The position of the constructor every call of `function` answers ([`Interface::answers`]): an import's, as its interface states it, and one the module defines, where its body returns a value the body binds to one, directly or through aliases.
///
/// A function that returns a call of another answers what that one does, so the calls are followed in a loop, however many there are, and what the last answers is filed for every function on the way.
fn answered(module: &Module, function: FunctionId, answers: &mut Answers) -> Option<u32> {
    let mut path = Vec::new();
    let mut next = function;
    let answer = loop {
        if let Some(known) = answers.get(&next) {
            break *known;
        }
        path.push(next);
        if let Some(interface) = module.imported(next) {
            break interface.answers;
        }
        // Filed ahead of its answer, so calls that come back to a function on the way answer none.
        answers.insert(next, None);
        let Some(rhs) = returned(module, next) else {
            break None;
        };
        match called(module, rhs) {
            Some(callee) => next = callee,
            None => break constructed(module, rhs),
        }
    };
    answers.extend(path.into_iter().map(|function| (function, answer)));

    answer
}

/// What the value `function` returns is bound to in its body, read through aliases, where its body binds it.
fn returned(module: &Module, function: FunctionId) -> Option<&Rhs> {
    let body = module.block(module.function(function)?.body)?;
    let Terminator::Return(Atom::Value(mut returned)) = body.terminator else {
        return None;
    };
    for &statement in body.statements.iter().rev() {
        let Some(Statement::Let { result, rhs }) = module.statement(statement) else {
            continue;
        };
        if *result != returned {
            continue;
        }
        match rhs {
            Rhs::Alias(Atom::Value(aliased)) => returned = *aliased,
            rhs => return Some(rhs),
        }
    }

    None
}

/// One region being evaluated: the blocks left to read, what it binds, its parameters among it, the atoms its aliases name, the nested members a read would force, and the functions already composed into it: what one does itself is composed once, however often it is reached, and what it applies of its arguments is read at every call that states them.
struct Scope<'a> {
    /// The blocks the region evaluates and the walk has not read yet.
    blocks: Vec<BlockId>,
    params: &'a [ValueId],
    bound: BTreeSet<ValueId>,
    aliases: BTreeMap<ValueId, Atom>,
    /// A nested group's computed members not yet read here, each with the initializer a read would force.
    nested: BTreeMap<ValueId, BlockId>,
    evaluated: BTreeSet<FunctionId>,
}

impl Scope<'_> {
    /// `value` is read, which forces it where it is a nested group's computed member no read has forced yet: its initializer is evaluated in this region.
    fn force(&mut self, value: ValueId) {
        self.blocks.extend(self.nested.remove(&value));
    }

    /// Follow a local alias chain to the atom it names.
    fn resolve(&self, atom: Atom) -> Atom {
        let mut atom = atom;
        let mut seen = BTreeSet::new();
        while let Atom::Value(value) = atom
            && seen.insert(value)
            && let Some(&aliased) = self.aliases.get(&value)
        {
            atom = aliased;
        }
        atom
    }

    /// Whether `value` comes from outside this region — a parameter or a capture — rather than being bound inside it.
    fn is_outer(&self, value: ValueId) -> bool {
        self.params.contains(&value) || !self.bound.contains(&value)
    }
}

impl<'c> Summaries<'c> {
    pub fn new(constructed: &'c Constructed) -> Self {
        Self {
            constructed,
            functions: BTreeMap::new(),
        }
    }

    /// What evaluating an initializer's region does, every function it names summarized first.
    fn initializer(&mut self, module: &Module, block: BlockId) -> Evaluation {
        self.settle(module, named(module, block));
        self.region(module, block, &[])
    }

    /// Summarize each of `functions`, and each function they reach, that no summary is held of yet.
    fn settle(&mut self, module: &Module, functions: impl IntoIterator<Item = FunctionId>) {
        let unsettled = |function: &FunctionId| !self.functions.contains_key(function);
        let mut names = BTreeMap::new();
        let components = strongly_connected(
            functions.into_iter().filter(|function| unsettled(function)),
            |function| {
                // An imported function's body is a stub, which says nothing.
                let named = match module.imported(function) {
                    Some(_) => BTreeSet::new(),
                    None => named(module, definition(module, function).body),
                };
                let next = named
                    .iter()
                    .copied()
                    .filter(|function| unsettled(function))
                    .collect::<Vec<_>>();
                names.insert(function, named);
                next
            },
        );
        for component in components {
            self.settle_component(module, &component, &names);
        }
    }

    /// Summarize `component`, functions that reach each other or one alone, every other function they name being summarized: `names` says which each names.
    fn settle_component(
        &mut self,
        module: &Module,
        component: &[FunctionId],
        names: &BTreeMap<FunctionId, BTreeSet<FunctionId>>,
    ) {
        let mut pending = BTreeSet::new();
        for &function in component {
            // An imported function's summary is its interface, settled where it was defined.
            let summary = match module.imported(function) {
                Some(interface) => imported(module, function, interface),
                None => {
                    pending.insert(function);
                    Evaluation::default()
                }
            };
            self.functions.insert(function, summary);
        }
        let mut callers = BTreeMap::<FunctionId, Vec<FunctionId>>::new();
        for &caller in component {
            for &callee in &names[&caller] {
                if component.binary_search(&callee).is_ok() {
                    callers.entry(callee).or_default().push(caller);
                }
            }
        }
        while let Some(function) = pending.pop_first() {
            let Function { params, body, .. } = definition(module, function);
            let evaluation = self.region(module, *body, params);
            if self.functions[&function] != evaluation {
                self.functions.insert(function, evaluation);
                pending.extend(callers.get(&function).into_iter().flatten());
            }
        }
    }

    /// Evaluate one eager region — a function body against its `params`, or an initializer against none — descending through control sub-blocks and nested groups' initializers, never into the body of a function the region merely constructs.
    fn region(&self, module: &Module, block: BlockId, params: &[ValueId]) -> Evaluation {
        let mut evaluation = Evaluation::default();
        let mut scope = Scope {
            blocks: vec![block],
            params,
            bound: params.iter().copied().collect(),
            aliases: BTreeMap::new(),
            nested: BTreeMap::new(),
            evaluated: BTreeSet::new(),
        };
        while let Some(block) = scope.blocks.pop() {
            let Some(block) = module.block(block) else {
                continue;
            };
            for &statement in &block.statements {
                match module.statement(statement) {
                    Some(Statement::Let { result, rhs }) => {
                        scope.bound.insert(*result);
                        scope.bound.extend(rhs.binders());
                        if let Rhs::Alias(atom) = rhs {
                            let atom = scope.resolve(*atom);
                            scope.aliases.insert(*result, atom);
                        }
                        for atom in rhs.operands() {
                            if let Atom::Value(value) = atom {
                                evaluation.direct.insert(value);
                                scope.force(value);
                            }
                        }
                        if performs(&Semantics::local_behavior(rhs)) {
                            evaluation.effect.get_or_insert(None);
                        }
                        self.application(module, rhs, &mut scope, &mut evaluation);
                        let taken = taken(module, rhs, &scope, self.constructed);
                        scope.blocks.extend(taken);
                    }
                    // A nested group's members are forced by need like the outer one's: an initializer is read into this region the first time the region reads its member, itself or through a function it evaluates, not merely because the group is bound here.
                    Some(Statement::Rec { group }) => {
                        if let Some(group) = module.rec_group(*group) {
                            for member in &group.values {
                                scope.bound.insert(member.value);
                                scope.nested.insert(member.value, member.init);
                            }
                        }
                    }
                    Some(Statement::Functions { .. }) | None => {}
                }
            }
            for atom in block.terminator.atoms() {
                if let Atom::Value(value) = atom {
                    evaluation.direct.insert(value);
                    scope.force(value);
                }
            }
            if Semantics::terminator(&block.terminator).may_exit {
                evaluation.effect.get_or_insert(None);
            }
        }
        evaluation
            .direct
            .retain(|value| !scope.bound.contains(value));
        evaluation
            .composed
            .retain(|value, _| !scope.bound.contains(value));
        evaluation
    }

    /// What a right-hand side applies: a direct call's callee with its arguments, or the mapper `ListMap` applies to every element.
    fn application(
        &self,
        module: &Module,
        rhs: &Rhs,
        scope: &mut Scope<'_>,
        evaluation: &mut Evaluation,
    ) {
        match rhs {
            Rhs::Apply { callee, arguments } => {
                let callee = scope.resolve(*callee);
                let arguments: Vec<Atom> = arguments
                    .iter()
                    .map(|&argument| scope.resolve(argument))
                    .collect();
                self.apply(module, callee, &arguments, scope, evaluation);
            }
            Rhs::Intrinsic {
                intrinsic: Intrinsic::ListMap,
                operands,
            } => {
                if let [_, mapper] = operands[..] {
                    let mapper = scope.resolve(mapper);
                    self.handed(module, mapper, scope, evaluation);
                }
            }
            _ => {}
        }
    }

    /// Apply `callee` to `arguments` inside the region being evaluated.
    fn apply(
        &self,
        module: &Module,
        callee: Atom,
        arguments: &[Atom],
        scope: &mut Scope<'_>,
        evaluation: &mut Evaluation,
    ) {
        match callee {
            Atom::Function(function) => {
                self.evaluated(module, function, arguments, scope, evaluation)
            }
            // A parameter's or a capture's body is the scope that binds it: it is applied here, and what the call passes along may be applied by it, so that is handed the same way.
            Atom::Value(value) if scope.is_outer(value) => {
                evaluation.applies.insert(value);
                for &argument in arguments {
                    self.handed(module, argument, scope, evaluation);
                }
            }
            // A closure whose function cannot be seen: dormant, the limit the module documentation states.
            Atom::Value(_) | Atom::Constant(_) => {}
        }
    }

    /// `function` runs inside the region, applied to `arguments` — or to arguments the callee chooses, unseen, when `arguments` is empty because the atom was handed rather than called. Its reads arrive here; each value it applies is the argument at that parameter's position, or a capture resolved in this scope.
    fn evaluated(
        &self,
        module: &Module,
        function: FunctionId,
        arguments: &[Atom],
        scope: &mut Scope<'_>,
        evaluation: &mut Evaluation,
    ) {
        let first = scope.evaluated.insert(function);
        // A function handed, or reaching itself, is run with no arguments the region sees: past the first time it adds nothing, which is where the walk ends.
        if !first && arguments.is_empty() {
            return;
        }
        let summary = &self.functions[&function];
        if first {
            for &value in summary.direct.iter().chain(summary.composed.keys()) {
                evaluation.composed.entry(value).or_insert(function);
                scope.force(value);
            }
            if summary.effect.is_some() {
                evaluation.effect.get_or_insert(Some(function));
            }
        }
        let params = params(module, function);
        for &applied in &summary.applies {
            match params.iter().position(|&param| param == applied) {
                Some(position) => {
                    if let Some(&argument) = arguments.get(position) {
                        self.handed(module, argument, scope, evaluation);
                    }
                }
                None if first => self.applied_capture(module, applied, scope, evaluation),
                None => {}
            }
        }
    }

    /// A function the region evaluates applies `value`, which it captured: it is whatever this scope calls that name, and a description is run by nothing that takes it ([`is_description`]).
    fn applied_capture(
        &self,
        module: &Module,
        value: ValueId,
        scope: &mut Scope<'_>,
        evaluation: &mut Evaluation,
    ) {
        match scope.resolve(Atom::Value(value)) {
            Atom::Function(function) if is_description(module, function) => {}
            Atom::Function(function) => self.evaluated(module, function, &[], scope, evaluation),
            Atom::Value(value) if scope.is_outer(value) => {
                evaluation.applies.insert(value);
            }
            Atom::Value(_) | Atom::Constant(_) => {}
        }
    }

    /// `atom` reaches a position that applies it: a function atom is evaluated here, with arguments the callee chooses, save a description, which nothing it is handed to runs ([`is_description`]); a parameter or capture is thereby applied; anything else is a constant or a closure whose function cannot be seen.
    fn handed(
        &self,
        module: &Module,
        atom: Atom,
        scope: &mut Scope<'_>,
        evaluation: &mut Evaluation,
    ) {
        match atom {
            Atom::Function(function) if is_description(module, function) => {}
            Atom::Function(function) => self.evaluated(module, function, &[], scope, evaluation),
            Atom::Value(value) if scope.is_outer(value) => {
                evaluation.applies.insert(value);
            }
            Atom::Value(_) | Atom::Constant(_) => {}
        }
    }
}
