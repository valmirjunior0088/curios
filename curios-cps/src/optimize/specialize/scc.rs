//! Recursive specialization shares one call graph and rechecks remaining contexts within each component.

use {
    super::{
        eligible_sccs, function_introductions, invariant_fixpoint, literal_value_map,
        scc_invariant_knowns, useful_knowns,
    },
    crate::{
        Atom, Callee, CopyBudget, CopyPlan, CopyPriority, FunctionId, KnownCall, Literal, Module,
        Node, NodeId, SCC_CLONE_WEIGHT_LIMIT, Scopes, ValueId, copy_bodies,
    },
    curios_common::ArenaId,
    std::{
        cell::OnceCell,
        collections::{BTreeMap, BTreeSet, HashMap},
        hash::{Hash, Hasher},
        mem::discriminant,
        rc::Rc,
    },
};

/// Context equality is the existing argument equality, including bitwise floating identity. Hashing is used only for lookup; the encounter vector and explicit priority determine traversal.
#[derive(Clone, PartialEq)]
struct Context {
    entry: FunctionId,
    args: Vec<Atom>,
}

impl Eq for Context {}

impl Hash for Context {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.entry.hash(state);
        self.args.len().hash(state);
        for atom in &self.args {
            discriminant(atom).hash(state);
            match atom {
                Atom::Value(value) => value.hash(state),
                Atom::Fun(function) => function.hash(state),
                Atom::Literal(literal) => {
                    discriminant(literal).hash(state);
                    match literal {
                        Literal::Nat(value) => value.hash(state),
                        Literal::Int(value) => value.hash(state),
                        Literal::Flt(value) => value.hash(state),
                        Literal::Bytes(value) => value.hash(state),
                    }
                }
                Atom::Filler => {}
            }
        }
    }
}

struct Group {
    context: Context,
    sites: Vec<NodeId>,
}

struct Component {
    members: BTreeSet<FunctionId>,
    params: BTreeMap<FunctionId, Vec<ValueId>>,
    owners: BTreeMap<ValueId, FunctionId>,
    internal: Vec<(FunctionId, Vec<Atom>)>,
    external: Vec<NodeId>,
    groups: Vec<Group>,
    intro: NodeId,
    extent: BTreeSet<NodeId>,
    /// What a copy of [`Self::extent`] weighs.
    weight: usize,
    /// The functions every remaining call hands the component.
    baseline: BTreeMap<ValueId, Atom>,
    disabled: bool,
}

impl Component {
    /// The functions `constraints` hand the component at every entry, each where its parameter's owner may name it: what a copy is made for. A literal is no reason for one. Where every entry agrees `scc_invariant_knowns` substitutes it with no copy, and what one context's literal buys a copy is at most a branch or a fold, a weight against the copy's size that no allowance here measures, where a function turns a call through a closure into a known call wherever the copy reaches it.
    fn functions(
        &self,
        constraints: &[(FunctionId, Vec<Atom>)],
        seeds: &BTreeMap<ValueId, Atom>,
        scopes: &OnceCell<Rc<Scopes>>,
        module: &Module,
    ) -> BTreeMap<ValueId, Atom> {
        useful_knowns(invariant_fixpoint(&self.params, constraints, seeds))
            .into_iter()
            .filter(|(param, atom)| match atom {
                Atom::Fun(function) => scopes
                    .get_or_init(|| module.scopes())
                    .functions
                    .get(&self.owners[param])
                    .is_some_and(|scope| scope.contains(function)),
                Atom::Literal(_) | Atom::Value(_) | Atom::Filler => false,
            })
            .collect()
    }

    /// Where a copy for `constraints` stands so that it may name every function they hand it: `None` where the component's own group may already name them, and otherwise the group binding one of the functions its body may not in whose scope every other such function and every member of the component can be named — the innermost of their groups, inside a body the component precedes. A function bound inside a member's own body asks for none: a copy carries its own, and no call from outside may name what is bound there. A context whose functions no one group sees together takes no copy of this kind.
    fn relocation(
        &self,
        constraints: &[(FunctionId, Vec<Atom>)],
        seeds: &BTreeMap<ValueId, Atom>,
        scopes: &OnceCell<Rc<Scopes>>,
        module: &Module,
        intros: &BTreeMap<FunctionId, NodeId>,
    ) -> Option<NodeId> {
        let outside = useful_knowns(invariant_fixpoint(&self.params, constraints, seeds))
            .into_iter()
            .filter_map(|(param, atom)| match atom {
                Atom::Fun(function)
                    if !scopes
                        .get_or_init(|| module.scopes())
                        .functions
                        .get(&self.owners[&param])
                        .is_some_and(|scope| scope.contains(&function)) =>
                {
                    Some(function)
                }
                _ => None,
            })
            .filter(|function| {
                intros
                    .get(function)
                    .is_none_or(|group| !self.extent.contains(group))
            })
            .collect::<BTreeSet<_>>();
        outside.iter().find_map(|function| {
            let group = intros.get(function)?;
            let scope = scopes
                .get_or_init(|| module.scopes())
                .functions
                .get(function)?;
            (outside.iter().all(|other| scope.contains(other))
                && self.members.iter().all(|member| scope.contains(member)))
            .then_some(*group)
        })
    }

    fn remaining(&self, module: &Module) -> Vec<(FunctionId, Vec<Atom>)> {
        let mut constraints = self.internal.clone();
        constraints.extend(self.external.iter().filter_map(|id| match &module[*id] {
            Node::ApplyFun {
                callee: Callee::Known(callee),
                args,
                ..
            } if self.members.contains(callee) => Some((*callee, args.clone())),
            _ => None,
        }));
        constraints
    }
}

struct Candidate {
    component: usize,
    group: usize,
    priority: CopyPriority,
    /// The `LetFun` the copy joins: the component's own, or the group binding a function the context hands it that the component's body may not name.
    intro: NodeId,
}

/// Apply independent SCC contexts under a lifetime allowance of copied weight. Remaining callers are re-solved locally after each copy; newly established generic facts stop that component for cleanup. A changed source or newly copied incoming call defers dependent components, without rebuilding the module-wide call analysis.
pub fn specialize_scc_calls(module: &mut Module, budget: &mut CopyBudget) -> bool {
    if !budget.admits(1) {
        return false;
    }
    let analysis = module.calls();
    // Read only where a context hands a function, so built only there, and before the first copy.
    let scopes = OnceCell::new();
    let mut seeds = literal_value_map(module);
    let global = scc_invariant_knowns(module, &analysis, &scopes, &seeds);
    seeds.extend(global);
    let intros = function_introductions(module);
    let mut components = Vec::new();
    let mut candidates = Vec::new();
    for members in eligible_sccs(module, &analysis) {
        let members = members.into_iter().collect::<BTreeSet<_>>();
        let Some(copy) =
            CopyPlan::functions_with_limit(module, members.clone(), SCC_CLONE_WEIGHT_LIMIT)
        else {
            continue;
        };
        if !budget.admits(copy.weight()) {
            continue;
        }
        let Some(&intro) = intros.get(members.first().expect("a component holds a member")) else {
            continue;
        };
        if members
            .iter()
            .any(|member| intros.get(member) != Some(&intro))
        {
            continue;
        }
        let params = members
            .iter()
            .map(|member| (*member, module[*member].params.clone()))
            .collect::<BTreeMap<_, _>>();
        let owners = params
            .iter()
            .flat_map(|(owner, params)| params.iter().map(|param| (*param, *owner)))
            .collect();
        let mut internal = Vec::new();
        let mut external = Vec::new();
        let mut groups: Vec<Group> = Vec::new();
        let mut indices = HashMap::new();
        for &member in &members {
            for site in &analysis.call_sites[&member] {
                let (id, args) = (site.id, &site.args);
                // A call the copy reproduces is the component's own: a member's, and one a function nested in a member makes back into the component. Read as a caller from outside, a call through a closure a member defines would stand as a context of its own and never constrain the others, so a context naming what that call changes would look known, and its copy, the original pruned behind it, would be the same component again at the next round.
                if copy.nodes().contains(&id) {
                    internal.push((member, args.clone()));
                } else {
                    external.push(id);
                    let context = Context {
                        entry: member,
                        args: args.clone(),
                    };
                    let index = *indices.entry(context.clone()).or_insert_with(|| {
                        let index = groups.len();
                        groups.push(Group {
                            context,
                            sites: Vec::new(),
                        });
                        index
                    });
                    groups[index].sites.push(id);
                }
            }
        }
        external.sort_unstable();
        let mut component = Component {
            members,
            params,
            owners,
            internal,
            external,
            groups,
            intro,
            weight: copy.weight(),
            extent: copy.into_nodes(),
            baseline: BTreeMap::new(),
            disabled: false,
        };
        component.baseline =
            component.functions(&component.remaining(module), &seeds, &scopes, module);
        for (index, group) in component.groups.iter().enumerate() {
            let mut constraints = component.internal.clone();
            constraints.push((group.context.entry, group.context.args.clone()));
            let context = component.functions(&constraints, &seeds, &scopes, module);
            let intro = component
                .relocation(&constraints, &seeds, &scopes, module, &intros)
                .unwrap_or(component.intro);
            if intro != component.intro
                || context
                    .iter()
                    .any(|(param, atom)| component.baseline.get(param) != Some(atom))
            {
                candidates.push(Candidate {
                    component: components.len(),
                    group: index,
                    priority: CopyPriority {
                        sites: group.sites.len(),
                        weight: component.weight,
                        first: group
                            .sites
                            .iter()
                            .map(|id| id.index())
                            .min()
                            .expect("a group is made by its first site"),
                    },
                    intro,
                });
            }
        }
        components.push(component);
    }
    candidates.sort_by_key(|candidate| candidate.priority);
    let mut touched = BTreeSet::new();
    let mut changed_callers = BTreeSet::new();
    let mut changed = false;
    for candidate in candidates {
        let component = &mut components[candidate.component];
        if component.disabled
            || !component.extent.is_disjoint(&touched)
            || !component.members.is_disjoint(&changed_callers)
            || !budget.admits(candidate.priority.weight)
            || !module
                .function_introduction(component.intro)
                .is_some_and(|intro| {
                    component
                        .members
                        .iter()
                        .all(|member| intro.functions.contains(member))
                })
        {
            continue;
        }
        let Some(mut intro) = module.function_introduction(candidate.intro) else {
            continue;
        };
        let group = &component.groups[candidate.group];
        let sites = group
            .sites
            .iter()
            .filter_map(|&id| {
                module.known_call(id).filter(|call| {
                    call.callee == group.context.entry && call.args == group.context.args
                })
            })
            .collect::<Vec<_>>();
        if sites.is_empty() {
            continue;
        }
        let Some(plan) = CopyPlan::functions_with_limit(
            module,
            component.members.clone(),
            SCC_CLONE_WEIGHT_LIMIT,
        ) else {
            continue;
        };
        if *plan.nodes() != component.extent {
            continue;
        }
        // The scopes the pass reads are the module's it began on.
        scopes.get_or_init(|| module.scopes());
        let first_node = module.nodes().len();
        let copies = copy_bodies(module, plan).functions;
        let clone = copies[&group.context.entry];
        intro
            .functions
            .extend(component.members.iter().map(|member| copies[member]));
        module.set_node(intro.id, intro.into_node());
        touched.insert(component.intro);
        touched.insert(candidate.intro);
        for site in sites {
            touched.insert(site.id);
            module.set_node(
                site.id,
                KnownCall {
                    callee: clone,
                    ..site
                }
                .into_node(),
            );
        }
        for index in first_node..module.nodes().len() {
            if let Node::ApplyFun {
                callee: Callee::Known(target),
                ..
            } = &module[NodeId::from_index(index)]
            {
                changed_callers.insert(*target);
            }
        }
        budget.charge(candidate.priority.weight);
        changed = true;
        component.disabled = !component.extent.is_disjoint(&touched)
            || component.functions(&component.remaining(module), &seeds, &scopes, module)
                != component.baseline;
    }
    changed
}

#[cfg(test)]
mod tests;
