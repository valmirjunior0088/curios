//! Interprocedural effect summaries — the fixed point over the oracle's leaves.
//!
//! Where [`Semantics`] reports one operation's node-local behavior, a [`Summary`] composes those leaves over the reference graph and the block structure, giving the total behavior of *evaluating* a function body, a right-hand side, or a statement — including every function it calls, the callback an intrinsic runs, and the sub-blocks its control forms evaluate. The inversion asks it whether a statement may run later than it is written, and [`droppable_functions`] reads off it which calls may not happen.
//!
//! **A function's summary names what it applies of what it was handed.** A function applying a parameter or a value it captures does what that value does, which its body cannot tell; so its summary is what its body does apart from those applications, beside the values it applies, and a call of it composes the summary with what the call hands: the argument where a parameter is applied, and the captured value, in scope at the call, where one is. A fold handed a pure stepper is then pure at its call, though the fold alone applies an unknown.
//!
//! **And what it applies each to.** A function handed on may apply what it is handed in turn, as a step of `/std/Nat/descend` applies the recursion. Only the function applying it knows what that is, so its summary says so: of each value it applies, what applying each argument does ([`Doing`]), joined over every place that applies it. A closure handed to many values does one thing at each, so what an argument does is one node however many hold it ([`Doings`]), and is found, handed on and joined once.
//!
//! Composition is conservative: an unknown callee or callback contributes the lattice top, and a function in a recursive component may diverge unless its definition was proved total above Core, which [`Function::total`](super::Function::total) carries down — this phase proves no termination of its own and re-derives none. Dormancy is structural: constructing a function contributes nothing — its summary is composed only where a call or callback invokes it. The walk of a region is iterative, so a deep one cannot overflow the native stack; what a call hands is followed once a value applied, so no deeper than its callee and what it hands are wide. Both are ordered by identity, so the result never depends on hash order.

use {
    super::{
        Allocation, Analysis, Atom, BlockId, FunctionId, Intrinsic, LocalBehavior, Module,
        ObservableBehavior, Rebindings, Rhs, Semantics, Statement, ValueId,
    },
    curios_tracing::sample,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet, btree_map::Entry},
        rc::Rc,
    },
};

/// The sample of how much one analysis followed: the values applied on the way through its calls and the arguments handed on there, over every round of its fixed point.
const FOLLOWED: &str = "summary::followed";

/// A per-function effect summary snapshot over one module state.
#[derive(Debug, Clone, Default)]
pub struct Summary {
    functions: BTreeMap<FunctionId, Applying>,
    /// The computation-free rebindings between a callee spelled as a value and the function it names, so a call through one is judged as that function rather than as an unknown — see [`Rebindings::resolve`].
    rebindings: Rebindings,
    parameters: Parameters,
}

/// The function each parameter is of, and its position there.
type Parameters = BTreeMap<ValueId, (FunctionId, usize)>;

/// What evaluating something does: its behavior apart from applying the values the function it stands in was handed, beside those of them it applies.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
struct Doing {
    behavior: LocalBehavior,
    applied: BTreeSet<ValueId>,
}

impl Doing {
    /// What applies nothing it was handed and behaves as `behavior`.
    fn only(behavior: LocalBehavior) -> Self {
        Self {
            behavior,
            applied: BTreeSet::new(),
        }
    }

    fn unknown() -> Self {
        Self::only(LocalBehavior::unknown())
    }

    /// Do `other` as well.
    fn join(&mut self, other: &Self) {
        self.behavior = self.behavior.join(other.behavior);
        self.applied.extend(&other.applied);
    }
}

/// What applying each argument does, of each value applied, whatever the argument is itself applied to. An argument past the last is unknown.
type Handing = BTreeMap<ValueId, Vec<Rc<Doing>>>;

/// What every argument met in an analysis does, two that do the same being one node: so a node stands for what it holds wherever it is asked for by its address, which this keeps for as long as anything asks, and `joined` compares them by address, so none may leave it.
#[derive(Debug, Default)]
struct Doings {
    held: HashSet<Rc<Doing>>,
    joined: HashMap<[*const Doing; 2], Rc<Doing>>,
    /// How much was followed to find them ([`FOLLOWED`]).
    followed: u64,
}

impl Doings {
    /// The one node that does what `doing` does.
    fn shared(&mut self, doing: Doing) -> Rc<Doing> {
        if let Some(held) = self.held.get(&doing) {
            return Rc::clone(held);
        }
        let held = Rc::new(doing);
        self.held.insert(Rc::clone(&held));
        held
    }

    /// The node that does what `one` and `other` both do.
    fn join(&mut self, one: &Rc<Doing>, other: &Rc<Doing>) -> Rc<Doing> {
        if Rc::ptr_eq(one, other) {
            return Rc::clone(one);
        }
        let pair = [Rc::as_ptr(one), Rc::as_ptr(other)];
        if let Some(joined) = self.joined.get(&pair) {
            return Rc::clone(joined);
        }
        let mut both = Doing::clone(one);
        both.join(other);
        let joined = self.shared(both);
        self.joined.insert(pair, Rc::clone(&joined));
        joined
    }

    /// Record in `handing` that `value` is applied to `arguments` as well: what each may be is joined over the places applying the value, and one some place says nothing of is unknown.
    fn hand(&mut self, handing: &mut Handing, value: ValueId, arguments: Vec<Rc<Doing>>) {
        match handing.entry(value) {
            Entry::Vacant(entry) => {
                entry.insert(arguments);
            }
            Entry::Occupied(mut entry) => {
                let held = entry.get_mut();
                held.truncate(arguments.len());
                for (one, other) in held.iter_mut().zip(&arguments) {
                    *one = self.join(one, other);
                }
            }
        }
    }
}

/// A function's summary: what evaluating its body does, and what it hands the values it was handed, those a function it hands on applies among them.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct Applying {
    body: Doing,
    handing: Handing,
}

impl Summary {
    /// Compute the summary to a fixed point over a verified module and its analysis.
    pub fn analyze(module: &Module, analysis: &Analysis) -> Self {
        let rebindings = Rebindings::analyze(module);
        // Seed: a recursive component's members may diverge *unless the definition they erased from was proved total*; everything else starts pure. The seed persists because updates join the previous summary in (the lattice only grows).
        let mut current = BTreeMap::<FunctionId, Applying>::new();
        let mut handed = BTreeMap::<FunctionId, BTreeSet<ValueId>>::new();
        let mut parameters = Parameters::new();
        for id in module.function_ids() {
            let function = module.function(id).expect("live function");
            // Recursion is why this stage cannot tell termination on its own, and the verdict is why it does not have to: it is the certifier's, decided above Core and carried down (see `Function::total`). Reading it here is what keeps a total recursive definition from being called divergent by everything that consults a summary.
            let recursive = analysis
                .component_of(id)
                .is_some_and(|component| analysis.is_recursive(component))
                && !function.total;
            let seed = if recursive {
                LocalBehavior {
                    observable: ObservableBehavior::none().with_divergence(),
                    ..LocalBehavior::pure()
                }
            } else {
                LocalBehavior::pure()
            };
            current.insert(
                id,
                Applying {
                    body: Doing::only(seed),
                    handing: Handing::new(),
                },
            );
            handed.insert(
                id,
                function
                    .params
                    .iter()
                    .chain(analysis.free_values(id))
                    .copied()
                    .collect(),
            );
            let positions = function.params.iter().enumerate();
            parameters.extend(positions.map(|(position, &value)| (value, (id, position))));
        }

        // Monotone fixed point over a finite lattice: behaviors join, the applied sets only grow within what each function was handed, and what is known of an argument only joins or is lost.
        let mut doings = Doings::default();
        // What a round finds of a function is read by those after it in the same round: a callee is mostly numbered before its callers, so a chain of calls is followed in one round, where it would take one for each of its links.
        loop {
            let mut changed = false;
            for id in module.function_ids() {
                let function = module.function(id).expect("live function");
                let mut scope = Scope::of(Some(&handed[&id]), &mut doings);
                let body = Composer {
                    module,
                    summaries: &current,
                    rebindings: &rebindings,
                    parameters: &parameters,
                }
                .region(vec![function.body], &mut scope);
                let handing = scope.handing;
                let previous = &current[&id];
                let mut updated = previous.clone();
                updated.body.join(&body);
                for (value, arguments) in handing {
                    doings.hand(&mut updated.handing, value, arguments);
                }
                if updated != *previous {
                    changed = true;
                    current.insert(id, updated);
                }
            }
            if !changed {
                break;
            }
        }
        sample!(FOLLOWED, doings.followed);

        Self {
            functions: current,
            rebindings,
            parameters,
        }
    }

    /// The total behavior of evaluating a right-hand side: its own operation, its callee or callback with what the call hands it, and every sub-block it evaluates. A value applied that names no function is an unknown, since nothing here says what was handed for it.
    pub fn rhs_behavior(&self, module: &Module, rhs: &Rhs) -> LocalBehavior {
        let composer = self.composer(module);
        let mut doings = Doings::default();
        let mut scope = Scope::of(None, &mut doings);
        Semantics::local_behavior(rhs)
            .join(composer.call(rhs, &mut scope).behavior)
            .join(composer.region(rhs.sub_blocks(), &mut scope).behavior)
    }

    /// The total behavior of executing a statement: a `Let` evaluates its right-hand side; binding functions performs nothing (dormancy), and so does binding a recursive group, whose computed members are forced by need — an initializer runs when something reads its member, and performs no effect in any arm a run takes, which typing gives, so what it can contribute then is a trap or divergence the language does not owe a program that never forces it.
    pub fn statement_behavior(&self, module: &Module, statement: &Statement) -> LocalBehavior {
        match statement {
            Statement::Let { rhs, .. } => self.rhs_behavior(module, rhs),
            Statement::Functions { .. } | Statement::Rec { .. } => LocalBehavior::pure(),
        }
    }

    fn composer<'a>(&'a self, module: &'a Module) -> Composer<'a> {
        Composer {
            module,
            summaries: &self.functions,
            rebindings: &self.rebindings,
            parameters: &self.parameters,
        }
    }
}

/// Where an application of a value is judged: inside a function, where one it was handed is recorded as applied, or with nothing known of what any value holds.
struct Scope<'a> {
    /// What the function was handed, its parameters and its captures; `None` outside every function.
    handed: Option<&'a BTreeSet<ValueId>>,
    /// What the values handed to it were found applied to.
    handing: Handing,
    /// What each argument handed to a value here does, found once however many are handed it.
    described: HashMap<Atom, Rc<Doing>>,
    doings: &'a mut Doings,
}

impl<'a> Scope<'a> {
    fn of(handed: Option<&'a BTreeSet<ValueId>>, doings: &'a mut Doings) -> Self {
        Self {
            handed,
            handing: Handing::new(),
            described: HashMap::new(),
            doings,
        }
    }

    fn holds(&self, value: ValueId) -> bool {
        self.handed.is_some_and(|handed| handed.contains(&value))
    }

    /// An application to `arguments` of `value`, one the function was handed.
    fn apply(&mut self, value: ValueId, arguments: Vec<Rc<Doing>>) -> Doing {
        self.doings.hand(&mut self.handing, value, arguments);
        Doing {
            behavior: LocalBehavior::pure(),
            applied: BTreeSet::from([value]),
        }
    }
}

/// A call of a known function, with the arguments where they are known.
struct Call<'a> {
    callee: FunctionId,
    arguments: Option<&'a [Atom]>,
}

/// A value applied on the way through a call: one its callee applies, or one that a function the callee applies does.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Place {
    /// The callee's value that function stands for, where it is one.
    under: Option<ValueId>,
    value: ValueId,
}

/// What one answer has joined already: the places it met, and the arguments of the callee's values, by their nodes.
#[derive(Default)]
struct Met {
    places: BTreeSet<Place>,
    arguments: BTreeSet<*const Doing>,
}

/// What a walk through one call has recorded: the places whose arguments it handed on, and what each argument does where the call stands, by the function standing over it and its node.
#[derive(Default)]
struct HandedOn {
    places: BTreeSet<Place>,
    arguments: BTreeMap<(Option<ValueId>, *const Doing), Rc<Doing>>,
}

/// The walk composing behaviors over one snapshot of the per-function summaries.
struct Composer<'a> {
    module: &'a Module,
    summaries: &'a BTreeMap<FunctionId, Applying>,
    rebindings: &'a Rebindings,
    parameters: &'a Parameters,
}

impl Composer<'_> {
    /// What every block reachable from `seeds` through control flow does, joined — never through a nested function body, whose behavior is composed only at its calls, nor a nested group's initializers, which are forced by need.
    fn region(&self, seeds: Vec<BlockId>, scope: &mut Scope<'_>) -> Doing {
        let mut doing = Doing::default();
        let mut seen = BTreeSet::new();
        let mut work = seeds;
        while let Some(id) = work.pop() {
            if !seen.insert(id) {
                continue;
            }
            let Some(block) = self.module.block(id) else {
                continue;
            };
            for &statement in &block.statements {
                match self.module.statement(statement) {
                    Some(Statement::Let { rhs, .. }) => {
                        doing.join(&Doing::only(Semantics::local_behavior(rhs)));
                        doing.join(&self.call(rhs, scope));
                        work.extend(rhs.sub_blocks());
                    }
                    Some(Statement::Rec { .. } | Statement::Functions { .. }) | None => {}
                }
            }
            doing.behavior.observable = doing
                .behavior
                .observable
                .join(Semantics::terminator(&block.terminator));
        }
        doing
    }

    /// What a right-hand side inherits from the function it calls or the callback it runs.
    fn call(&self, rhs: &Rhs, scope: &mut Scope<'_>) -> Doing {
        match rhs {
            Rhs::Apply { callee, arguments } => self.apply(*callee, Some(arguments), scope),
            Rhs::Intrinsic {
                intrinsic: Intrinsic::ListMap,
                operands,
            } => operands
                .get(1)
                .map_or_else(Doing::unknown, |&mapper| self.apply(mapper, None, scope)),
            _ => Doing::default(),
        }
    }

    /// Applying `atom` to `arguments`, or to what nothing here knows where they are `None`: a known function contributes its summary and what applying each value it applies does ([`Composer::through`]), and a value handed to the function around is recorded with what each argument does.
    fn apply(&self, atom: Atom, arguments: Option<&[Atom]>, scope: &mut Scope<'_>) -> Doing {
        match self.rebindings.resolve(atom) {
            Atom::Function(callee) => {
                let call = Call { callee, arguments };
                let body = &self.summary(callee).body;
                let places = body
                    .applied
                    .iter()
                    .map(|&value| Place { under: None, value });
                self.joined(
                    body.behavior,
                    places,
                    &call,
                    &mut Met::default(),
                    &mut HandedOn::default(),
                    scope,
                )
            }
            Atom::Value(value) if scope.holds(value) => {
                // With no argument known the list is empty, and each past its end is unknown.
                let handed = arguments
                    .unwrap_or_default()
                    .iter()
                    .map(|&argument| self.described(argument, scope))
                    .collect();
                scope.apply(value, handed)
            }
            Atom::Value(_) | Atom::Constant(_) => Doing::unknown(),
        }
    }

    /// What applying `argument` does, whatever it is applied to.
    fn described(&self, argument: Atom, scope: &mut Scope<'_>) -> Rc<Doing> {
        if let Some(described) = scope.described.get(&argument) {
            return Rc::clone(described);
        }
        let doing = self.apply(argument, None, scope);
        let described = scope.doings.shared(doing);
        scope.described.insert(argument, Rc::clone(&described));
        described
    }

    /// `behavior`, with what applying each of `places` does through `call`.
    fn joined(
        &self,
        behavior: LocalBehavior,
        places: impl Iterator<Item = Place>,
        call: &Call<'_>,
        met: &mut Met,
        handed_on: &mut HandedOn,
        scope: &mut Scope<'_>,
    ) -> Doing {
        let mut doing = Doing::only(behavior);
        for place in places {
            scope.doings.followed += 1;
            // One already met is joined already.
            if met.places.insert(place) {
                doing.join(&self.through(place, call, met, handed_on, scope));
            }
        }
        doing
    }

    /// What applying the value at `place` does, through `call`: the argument the call hands, for a parameter of the callee, judged with what the callee applies it to; what the callee applies it to, for a parameter of that argument; and the captured value itself, in scope at the call, for a capture of either.
    ///
    /// `met` holds what is joined into one answer, and `handed_on` what is recorded already, so a recursion through what a call hands is followed once, and an argument handed to many values is read once.
    fn through(
        &self,
        place: Place,
        call: &Call<'_>,
        met: &mut Met,
        handed_on: &mut HandedOn,
        scope: &mut Scope<'_>,
    ) -> Doing {
        let Place { under, value } = place;
        let value = match under {
            None => match self.stands_for(value, call) {
                Some(Atom::Function(function)) => {
                    let body = &self.summary(function).body;
                    let places = body.applied.iter().map(|&applied| Place {
                        under: Some(value),
                        value: applied,
                    });
                    return self.joined(body.behavior, places, call, met, handed_on, scope);
                }
                Some(Atom::Value(value)) => value,
                Some(Atom::Constant(_)) | None => return Doing::unknown(),
            },
            Some(applied) => match self.parameter(self.applied_as(applied, call), value) {
                Some(position) => {
                    let handed = self.summary(call.callee).handing[&applied].get(position);
                    let Some(handed) = handed else {
                        return Doing::unknown();
                    };
                    if !met.arguments.insert(Rc::as_ptr(handed)) {
                        return Doing::default();
                    }
                    let places = handed
                        .applied
                        .iter()
                        .map(|&value| Place { under: None, value });
                    return self.joined(handed.behavior, places, call, met, handed_on, scope);
                }
                None => value,
            },
        };
        if !scope.holds(value) {
            return Doing::unknown();
        }

        // Read once however many answers name it, each argument an answer of its own.
        if handed_on.places.insert(place) {
            let applier = under.map_or(call.callee, |applied| self.applied_as(applied, call));
            let mut arguments = Vec::new();
            for argument in &self.summary(applier).handing[&place.value] {
                scope.doings.followed += 1;
                let asked = (under, Rc::as_ptr(argument));
                let read = match handed_on.arguments.get(&asked) {
                    Some(read) => Rc::clone(read),
                    None => {
                        let places = argument.applied.iter().map(|&value| Place { under, value });
                        let doing = self.joined(
                            argument.behavior,
                            places,
                            call,
                            &mut Met::default(),
                            handed_on,
                            scope,
                        );
                        let read = scope.doings.shared(doing);
                        handed_on.arguments.insert(asked, Rc::clone(&read));
                        read
                    }
                };
                arguments.push(read);
            }
            return scope.apply(value, arguments);
        }
        Doing {
            behavior: LocalBehavior::pure(),
            applied: BTreeSet::from([value]),
        }
    }

    /// What `value`, one the callee was handed, is at `call`: the argument for a parameter, and itself for a capture, or `None` where the call says nothing of it.
    fn stands_for(&self, value: ValueId, call: &Call<'_>) -> Option<Atom> {
        let atom = match self.parameter(call.callee, value) {
            Some(position) => *call.arguments?.get(position)?,
            None => Atom::Value(value),
        };

        Some(self.rebindings.resolve(atom))
    }

    /// The function `call` hands for `value`, which the callee was found to apply as one.
    fn applied_as(&self, value: ValueId, call: &Call<'_>) -> FunctionId {
        match self.stands_for(value, call) {
            Some(Atom::Function(function)) => function,
            Some(Atom::Value(_) | Atom::Constant(_)) | None => {
                unreachable!("a place stands under a function the call hands")
            }
        }
    }

    /// The position of `value` among the parameters of `function`, or `None` for a capture.
    fn parameter(&self, function: FunctionId, value: ValueId) -> Option<usize> {
        self.parameters
            .get(&value)
            .filter(|(of, _)| *of == function)
            .map(|&(_, position)| position)
    }

    /// The seed covers every live function and a verified module references only live functions, so a miss is a broken snapshot discipline, never a program property.
    fn summary(&self, function: FunctionId) -> &Applying {
        self.summaries
            .get(&function)
            .expect("a live callee has a summary")
    }
}

#[cfg(test)]
mod tests;

/// Which source functions a dead call of may simply not happen, and on what each call must hand them: the carried termination verdict met with this stage's effect summary. A function is droppable, given the values it applies of what it was handed, where it was proved total and does nothing observable besides those applications — a call of it may then go where it hands a function droppable on its own for each of them; `None` is never.
///
/// **Both halves are needed and neither is this stage's to invent.** Termination is decided once, above Core, by the certifier's walk, and arrives on [`Function::total`](crate::Function::total). Freedom from effects is this stage's interprocedural summary, which is ANF's and dissolves at this boundary — item granularity and per-function behavior become the entry's initialization code. So the conjunction is computed from the two where both are in hand, by explication into CPS (`curios-explicate`), whose functions carry it, with the termination verdict beside it for the loop contification makes of one, and by the rebase, which leaves a recursion it may drop to the placement that reads the same fact below.
///
/// A mutable allocation is excluded because a program can tell one from another of equal contents; an immutable one is not, which is the case this exists for — a list built and never read is a list that need not be built. What may trap is not excluded either: each such operation takes the proof that rules its trap out, so its trap is a compiler's fault and no event a dropped call loses. Nor is what may be refused for its size, which no proof rules out: a value nothing reads need not fit, so a program that drops one goes on where building it would have stopped it.
pub fn droppable_functions(source: &Module) -> BTreeMap<FunctionId, Option<BTreeSet<ValueId>>> {
    let summary = Summary::analyze(source, &Analysis::analyze(source));
    summary
        .functions
        .iter()
        .map(|(&id, Applying { body, .. })| {
            let Doing { behavior, applied } = body;
            let observable = behavior.observable;
            let droppable = source.function(id).is_some_and(|function| function.total)
                && !observable.host_effect
                && !observable.state_read
                && !observable.state_write
                && !observable.may_exit
                && !observable.may_diverge
                && behavior.operational.allocation != Allocation::Mutable;
            (id, droppable.then(|| applied.clone()))
        })
        .collect()
}
