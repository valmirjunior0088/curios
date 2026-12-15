//! Derived analyses — computed on demand from the current module state as one immutable snapshot, never maintained as shadow state.
//!
//! The snapshot holds exactly the facts its consumers need: per-value use counts, per-function lexical free values (functions store no capture lists — this is where captures come from), the function reference graph (an edge for a referenced function atom and for a function bound within another's body, so recursion through nesting is visible), and its strongly connected components with a recursion test. All maps are ordered, every walk the snapshot takes is an explicit worklist, the components are `curios-common`'s search's over the functions in identity order, and the same module always produces an equal snapshot.
//!
//! Precondition: the module verifies. Analysis of an unverified module may produce arbitrary (but still terminating) results.

#[cfg(test)]
mod tests;

use {
    super::{Atom, BlockId, FunctionId, Module, Statement, StatementId, ValueId},
    curios_common::{recurse, strongly_connected},
    curios_tracing::profile,
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet},
        rc::Rc,
    },
};

/// An immutable analysis snapshot of one module state.
#[derive(Debug, PartialEq, Eq)]
pub struct Analysis {
    /// Use counts, indexed by `ValueId`. A dense arena index, so a `Vec` is both faster and *more* obviously deterministic than a map: it cannot be iterated in any order but id order. Never iterated in practice — read only through [`Analysis::value_uses`].
    value_uses: Vec<usize>,
    free_values: BTreeMap<FunctionId, BTreeSet<ValueId>>,
    references: BTreeMap<FunctionId, BTreeSet<FunctionId>>,
    components: Vec<Vec<FunctionId>>,
    component_of: BTreeMap<FunctionId, usize>,
}

/// What one region's walk collected. A region is a function's immediate body subtree — its blocks and their sub-blocks, but not the bodies of functions bound inside it — or the module's top level (items plus entry).
#[derive(Default)]
struct Region {
    used: BTreeSet<ValueId>,
    bound: BTreeSet<ValueId>,
    references: BTreeSet<FunctionId>,
    children: Vec<FunctionId>,
}

impl Analysis {
    /// Analyze the module's current state.
    pub fn analyze(module: &Module) -> Self {
        profile!("analysis::analyze");
        let mut value_uses = vec![0usize; module.values().len()];

        // Walk the top level and every live function as separate regions. The top level contributes use counts but is not itself a function region.
        walk_region(
            module,
            module.items().iter().copied(),
            module.entry().into_iter().collect(),
            &mut value_uses,
        );
        let mut regions: BTreeMap<FunctionId, Region> = BTreeMap::new();
        for (index, slot) in module.functions().iter().enumerate() {
            let Some(function) = slot else { continue };
            let id = FunctionId(index as u32);
            let mut region = walk_region(
                module,
                std::iter::empty(),
                vec![function.body],
                &mut value_uses,
            );
            region.bound.extend(function.params.iter().copied());
            regions.insert(id, region);
        }

        // Nesting: the region a function is bound in is its parent; functions bound at the top level are roots. Depths order the free-value propagation so children resolve before their parents.
        let mut parents: BTreeMap<FunctionId, FunctionId> = BTreeMap::new();
        for (&id, region) in &regions {
            for &child in &region.children {
                parents.insert(child, id);
            }
        }
        let mut depths: BTreeMap<FunctionId, usize> = BTreeMap::new();
        let mut queue: Vec<(FunctionId, usize)> = regions
            .keys()
            .filter(|id| !parents.contains_key(id))
            .map(|&id| (id, 0))
            .collect();
        while let Some((id, depth)) = queue.pop() {
            depths.insert(id, depth);
            queue.extend(
                regions[&id]
                    .children
                    .iter()
                    .map(|&child| (child, depth + 1)),
            );
        }

        // Free values, deepest first: a function frees what its region uses and what the functions bound inside it free, minus what its region (and parameter list) binds.
        let mut order: Vec<FunctionId> = regions.keys().copied().collect();
        order.sort_by_key(|id| std::cmp::Reverse((depths[id], *id)));
        let mut free_values: BTreeMap<FunctionId, BTreeSet<ValueId>> = BTreeMap::new();
        for id in order {
            let region = &regions[&id];
            let mut free: BTreeSet<ValueId> = region.used.clone();
            for &child in &region.children {
                free.extend(free_values.get(&child).into_iter().flatten().copied());
            }
            free.retain(|value| !region.bound.contains(value));
            free_values.insert(id, free);
        }

        let references: BTreeMap<FunctionId, BTreeSet<FunctionId>> = regions
            .iter()
            .map(|(&id, region)| (id, region.references.clone()))
            .collect();

        let components = strongly_connected(references.keys().copied(), |function| {
            references[&function]
                .iter()
                .copied()
                .filter(|referenced| references.contains_key(referenced))
        });
        let component_of = components
            .iter()
            .enumerate()
            .flat_map(|(index, members)| members.iter().map(move |&member| (member, index)))
            .collect();

        Self {
            value_uses,
            free_values,
            references,
            components,
            component_of,
        }
    }

    /// How many times a value is referenced as an operand or terminator atom anywhere in the module. Definitions are not uses; a value nothing references answers zero.
    pub fn value_uses(&self, value: ValueId) -> usize {
        self.value_uses.get(value.index()).copied().unwrap_or(0)
    }

    /// The values a function references but does not bind — its derived captures, including values reached only through functions bound inside its body.
    pub fn free_values(&self, function: FunctionId) -> &BTreeSet<ValueId> {
        self.free_values
            .get(&function)
            .unwrap_or_else(|| panic!("{function} was not live where it was analysed"))
    }

    /// The functions a function references — by atom, or by binding them within its body.
    pub fn references(&self, function: FunctionId) -> &BTreeSet<FunctionId> {
        self.references
            .get(&function)
            .unwrap_or_else(|| panic!("{function} was not live where it was analysed"))
    }

    /// The strongly connected components of the reference graph, each sorted, in deterministic condensation (reverse topological) order.
    pub fn components(&self) -> &[Vec<FunctionId>] {
        &self.components
    }

    /// The index into [`components`](Self::components) of the component a function belongs to.
    pub fn component_of(&self, function: FunctionId) -> Option<usize> {
        self.component_of.get(&function).copied()
    }

    /// Whether a component is recursive: more than one member, or a member referencing itself.
    pub fn is_recursive(&self, component: usize) -> bool {
        let members = &self.components[component];
        members.len() > 1
            || members
                .iter()
                .any(|&member| self.references(member).contains(&member))
    }
}

/// Per-function free values on demand — [`Analysis::free_values`]'s derivation for one function at a time, for a consumer that closes over a handful of functions and has no other question to put to a snapshot.
///
/// The closed-term evaluator is that consumer. Closing a function is the one thing it asks, and a fresh snapshot every round of a module that grows tenfold under its own reification would re-derive use counts and a reference graph nobody reads. The memo derives exactly what the snapshot would — the same region walk, the same children, the same set — so a closure records its captures in the same order, and a function the module does not hold answers empty as the snapshot's lookup does.
pub struct FreeValues<'m> {
    module: &'m Module,
    memo: RefCell<BTreeMap<FunctionId, Rc<BTreeSet<ValueId>>>>,
}

impl<'m> FreeValues<'m> {
    pub fn new(module: &'m Module) -> Self {
        Self {
            module,
            memo: RefCell::new(BTreeMap::new()),
        }
    }

    /// The values `function` references but does not bind — its derived captures, including values reached only through functions bound inside its body.
    pub fn of(&self, function: FunctionId) -> Rc<BTreeSet<ValueId>> {
        if let Some(free) = self.memo.borrow().get(&function) {
            return Rc::clone(free);
        }
        // With room to recurse: a function's captures are its children's, as deep as functions nest.
        let free = Rc::new(recurse(|| self.derive(function)));
        self.memo.borrow_mut().insert(function, Rc::clone(&free));
        free
    }

    /// [`Analysis::analyze`]'s free-value step for one function: what its region uses and what the functions bound inside it free, minus what its region and parameter list bind. Nesting is a tree, so the recursion through children terminates.
    fn derive(&self, function: FunctionId) -> BTreeSet<ValueId> {
        let definition = self
            .module
            .function(function)
            .unwrap_or_else(|| panic!("{function} is live where its captures are asked for"));
        let mut region = walk_region(
            self.module,
            std::iter::empty(),
            vec![definition.body],
            &mut [],
        );
        region.bound.extend(definition.params.iter().copied());
        let mut free = region.used;
        for &child in &region.children {
            free.extend(self.of(child).iter().copied());
        }
        free.retain(|value| !region.bound.contains(value));
        free
    }
}

/// Walk one region iteratively: the given statements (the top level's items), then every block reachable through statement sub-blocks and recursive-group initializers — never entering a bound function's body.
fn walk_region(
    module: &Module,
    items: impl IntoIterator<Item = StatementId>,
    blocks: Vec<BlockId>,
    value_uses: &mut [usize],
) -> Region {
    let mut region = Region::default();
    let mut statements: Vec<StatementId> = items.into_iter().collect();
    let mut blocks = blocks;

    let mut use_atom = |region: &mut Region, atom: Atom| match atom {
        Atom::Value(value) => {
            if let Some(count) = value_uses.get_mut(value.index()) {
                *count += 1;
            }
            region.used.insert(value);
        }
        Atom::Function(function) => {
            region.references.insert(function);
        }
        Atom::Constant(_) => {}
    };

    loop {
        if let Some(statement) = statements.pop() {
            match module.statement(statement).expect("live statement") {
                Statement::Let { result, rhs } => {
                    region.bound.insert(*result);
                    for atom in rhs.operands() {
                        use_atom(&mut region, atom);
                    }
                    region.bound.extend(rhs.binders());
                    blocks.extend(rhs.sub_blocks());
                }
                Statement::Functions { functions } => {
                    region.references.extend(functions.iter().copied());
                    region.children.extend(functions.iter().copied());
                }
                Statement::Rec { group } => {
                    let group = module.rec_group(*group).expect("live group");
                    region.references.extend(group.functions.iter().copied());
                    region.children.extend(group.functions.iter().copied());
                    for member in &group.values {
                        region.bound.insert(member.value);
                        blocks.push(member.init);
                    }
                }
            }
            continue;
        }
        let Some(block) = blocks.pop() else { break };
        let block = module.block(block).expect("live block");
        statements.extend(block.statements.iter().copied());
        for atom in block.terminator.atoms() {
            use_atom(&mut region, atom);
        }
    }
    region
}
