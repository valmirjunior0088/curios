//! Specialization of self-recursive functions on literal constructor spines.
//!
//! The closed-term evaluator leaves one shape it cannot finish: a self-recursive function applied to a **constant** inductive value with *runtime* companion arguments — `Fmt/go_with` over a parsed format-string spine, with a runtime `finish` and accumulator. CPS never runs closed recursion to a constant, so this residual would ship the whole combinator web unless the arena unrolls it.
//!
//! This pass mints one specialized function per `(target, position, spine)`: a verbatim deep copy with the baked parameter dropped and instead bound locally to the reified spine — *binding, not substitution* — then folded: a match on the now-known spine takes its arm, a known projection reads its field, and a self-recursive call whose spine argument folds to a literal is rewritten to that literal's specialization. A copy keeps every arm of the function it copies, and one whose type another of its parameters decides may read the spine as another kind — a match on a product or on a constructor of another family, a projection of a construction or of a product of another schema; no run arrives there, so the block ends at that read as unreachable rather than answer it with a field or an arm of what was built ([A read is no evidence of what its operand is](../../../../documentation/design/compilation/a-read-is-no-evidence-of-what-its-operand-is.md)). One is minted once for each `(target, position, spine)`, so a recursion that comes back to a spine it had calls the copy already made, and one whose literals never repeat is ended by the budgets of mints and of nodes. A recursive call whose spine does not fold falls back to the generic target — always correct, never required to fire.

#[cfg(test)]
mod tests;

use {
    super::{ReifyBudget, ReifyScope, Value, deep_copy_function, reify, reify_check},
    crate::{
        Analysis, Atom, BlockId, ConstructorId, Function, FunctionId, Module, ProductId, Rhs,
        Statement, StatementId, Terminator, ValueId, control_blocks,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet},
        fmt::Write,
        rc::Rc,
    },
};

/// Module-wide cap on minted specializations. A format spine of `k` directives mints about `2k + 1`.
const MAX_SPECIALIZATIONS: usize = 64;

/// A literal larger than this many nodes is not a specialization key.
const MAX_SPINE_NODES: usize = 256;

/// Module-wide cap on what minting may *materialize*, in arena entries.
///
/// [`MAX_SPECIALIZATIONS`] bounds how many specializations are minted and says nothing about how large each one is, so alone it bounds a count while the cost is a product: sixty-four copies of a large self-recursive target multiply the module exactly as unbounded closure reification would. Counting mints is the cheap half of the answer; this is the other half.
const MAX_SPECIALIZATION_NODES: usize = 100_000;

/// Specialize every eligible literal-spine call site, module-wide.
pub fn specialize_literal_spines(module: &mut Module) {
    profile!("specialize_literal_spines");
    let analysis = Analysis::analyze(module);
    let targets = find_targets(module, &analysis);
    if targets.is_empty() {
        return;
    }

    let def_index = definition_index(module);
    let sites = plan_sites(module, &def_index, &targets);
    if sites.is_empty() {
        return;
    }

    let mut minter = Minter::new();
    let mut rewrites = Vec::<(StatementId, ValueId, FunctionId, usize)>::new();
    for site in sites {
        if let Some(spec) = minter.request(module, site.target, site.position, &site.spine) {
            rewrites.push((site.statement, site.result, spec, site.position));
        }
    }

    // Taking a match arm orphans the untaken arms' values; they stay live until the following prune tombstones them, so verification is deferred to the end of the driver.
    apply(module, &minter, rewrites);
}

struct Target {
    params: usize,
}

struct Site {
    statement: StatementId,
    result: ValueId,
    target: FunctionId,
    position: usize,
    spine: Value,
}

/// The specializable targets: directly self-recursive functions bound by a one-member `Functions` item, so the target and everything it names stay in scope where its specializations install. The function may sit in a larger recursive component — the fold only re-specializes its *direct* self calls, and the copy redirects them to the generic original.
fn find_targets(module: &Module, analysis: &Analysis) -> BTreeMap<FunctionId, Target> {
    let mut targets = BTreeMap::new();
    for &item in module.items() {
        let Some(Statement::Functions { functions }) = module.statement(item) else {
            continue;
        };
        let [function] = functions.as_slice() else {
            continue;
        };
        let is_self_recursive = analysis.references(*function).contains(function);
        if is_self_recursive && let Some(definition) = module.function(*function) {
            targets.insert(
                *function,
                Target {
                    params: definition.params.len(),
                },
            );
        }
    }
    targets
}

/// Every value's defining `Let` statement, for structural literal resolution.
fn definition_index(module: &Module) -> BTreeMap<ValueId, StatementId> {
    let mut index = BTreeMap::new();
    for (position, slot) in module.statements().iter().enumerate() {
        if let Some(Statement::Let { result, .. }) = slot {
            index.insert(*result, StatementId(position as u32));
        }
    }
    index
}

fn plan_sites(
    module: &Module,
    def_index: &BTreeMap<ValueId, StatementId>,
    targets: &BTreeMap<FunctionId, Target>,
) -> Vec<Site> {
    // A site inside a target's own region is excluded: its rewrite would make the target's body reference the specialization group, which installs *after* the target's binding item — a forward reference the verifier rejects. Self-recursion over a literal spine specializes only inside minted copies, whose shared group keeps every reference backward.
    let own_statements: BTreeMap<FunctionId, BTreeSet<StatementId>> = targets
        .keys()
        .map(|&target| {
            let statements = region_blocks(module, target)
                .into_iter()
                .filter_map(|block| module.block(block))
                .flat_map(|block| block.statements.iter().copied())
                .collect();
            (target, statements)
        })
        .collect();

    let mut sites = Vec::new();
    for (position, slot) in module.statements().iter().enumerate() {
        let Some(Statement::Let {
            result,
            rhs: Rhs::Apply { callee, arguments },
        }) = slot
        else {
            continue;
        };
        let Atom::Function(target) = callee else {
            continue;
        };
        let Some(info) = targets.get(target) else {
            continue;
        };
        if arguments.len() != info.params {
            continue;
        }
        if own_statements[target].contains(&StatementId(position as u32)) {
            continue;
        }
        if let Some((argument_position, spine)) = spine_argument(module, def_index, arguments) {
            sites.push(Site {
                statement: StatementId(position as u32),
                result: *result,
                target: *target,
                position: argument_position,
                spine,
            });
        }
    }
    sites
}

/// The first argument that resolves to a constructor-shaped literal spine.
fn spine_argument(
    module: &Module,
    def_index: &BTreeMap<ValueId, StatementId>,
    arguments: &[Atom],
) -> Option<(usize, Value)> {
    arguments.iter().enumerate().find_map(|(position, &atom)| {
        let mut budget = MAX_SPINE_NODES;
        match resolve_literal(module, def_index, atom, &mut budget) {
            Some(spine @ Value::Construct(..)) => Some((position, spine)),
            _ => None,
        }
    })
}

/// The compile-time literal an atom names, following aliases: a constant, or a construction over further literals. Bounded, so a deep or cyclic chain terminates.
fn resolve_literal(
    module: &Module,
    def_index: &BTreeMap<ValueId, StatementId>,
    atom: Atom,
    budget: &mut usize,
) -> Option<Value> {
    if *budget == 0 {
        return None;
    }
    *budget -= 1;
    match atom {
        Atom::Constant(constant) => Some(Value::from_constant(module.constant(constant)?)),
        Atom::Value(value) => {
            let Some(Statement::Let { rhs, .. }) = module.statement(*def_index.get(&value)?) else {
                return None;
            };
            match rhs {
                Rhs::Alias(inner) => resolve_literal(module, def_index, *inner, budget),
                Rhs::Construct {
                    constructor,
                    fields,
                } => Some(Value::Construct(
                    *constructor,
                    Rc::new(resolve_fields(module, def_index, fields, budget)?),
                )),
                Rhs::Product { schema, fields } => Some(Value::Product(
                    *schema,
                    Rc::new(resolve_fields(module, def_index, fields, budget)?),
                )),
                _ => None,
            }
        }
        Atom::Function(_) => None,
    }
}

fn resolve_fields(
    module: &Module,
    def_index: &BTreeMap<ValueId, StatementId>,
    fields: &[Atom],
    budget: &mut usize,
) -> Option<Vec<Value>> {
    fields
        .iter()
        .map(|&field| resolve_literal(module, def_index, field, budget))
        .collect()
}

/// A deterministic structural key for a literal spine.
fn spine_key(value: &Value, out: &mut String) {
    match value {
        Value::Unit => out.push('u'),
        Value::Bool(bit) => {
            let _ = write!(out, "b{bit}");
        }
        Value::Nat(number) => {
            let _ = write!(out, "n{number}");
        }
        Value::Byte(byte) => {
            let _ = write!(out, "x{byte}");
        }
        Value::Int(number) => {
            let _ = write!(out, "i{number}");
        }
        Value::Flt(number) => {
            let _ = write!(out, "f{:016x}", number.to_bits());
        }
        Value::Handle(token) => {
            let _ = write!(out, "o{token}");
        }
        Value::Bytes(packed) => {
            let _ = write!(out, "d{:?}", packed.as_bytes());
        }
        Value::List(elements) => {
            out.push('[');
            for element in elements.elements().iter() {
                spine_key(element, out);
                out.push(',');
            }
            out.push(']');
        }
        Value::Product(schema, fields) => {
            let _ = write!(out, "P{}(", schema.index());
            for field in fields.iter() {
                spine_key(field, out);
                out.push(',');
            }
            out.push(')');
        }
        Value::Construct(constructor, fields) => {
            let _ = write!(out, "K{}(", constructor.index());
            for field in fields.iter() {
                spine_key(field, out);
                out.push(',');
            }
            out.push(')');
        }
        Value::Closure(_) => out.push_str("<closure>"),
    }
}

/// Mints and memoizes specializations, remembering each against its target for installation.
struct Minter {
    memo: BTreeMap<String, FunctionId>,
    minted: BTreeMap<FunctionId, Vec<FunctionId>>,
    budget: usize,
    nodes: usize,
}

impl Minter {
    fn new() -> Self {
        Self {
            memo: BTreeMap::new(),
            minted: BTreeMap::new(),
            budget: MAX_SPECIALIZATIONS,
            nodes: MAX_SPECIALIZATION_NODES,
        }
    }

    /// The specialization of `target` at `position` for `spine`, minted (and recursively folded) on first use.
    fn request(
        &mut self,
        module: &mut Module,
        target: FunctionId,
        position: usize,
        spine: &Value,
    ) -> Option<FunctionId> {
        let mut key = String::new();
        let _ = write!(key, "{}:{}:", target.index(), position);
        spine_key(spine, &mut key);
        if let Some(&spec) = self.memo.get(&key) {
            return Some(spec);
        }
        if self.budget == 0 {
            return None;
        }
        self.budget -= 1;

        // Materialize the spine locally, deep-copy the target, drop the baked parameter and bind it to the spine ahead of the copied body. Dry-run first so a declined mint strands nothing.
        // One scope for this mint's probe and its real run: the module does not change between them, and sharing it across *mints* would be unsound because a deep copy rewrites bodies the scope has already answered for.
        let mut scope = ReifyScope::new();
        {
            let mut probe = ReifyBudget::new();
            reify_check(module, spine, &mut probe, &mut scope).ok()?;
        }
        // Weigh what the copy will materialize before anything is written: a mint is bounded by size as well as by count, and one declined for its size strands no spine.
        let weight = scope.weigh(module, target)?;
        if weight > self.nodes {
            return None;
        }
        let mut prelude = Vec::new();
        let mut reify_budget = ReifyBudget::new();
        let spine_atom = reify(module, spine, &mut reify_budget, &mut prelude, &mut scope).ok()?;
        self.nodes -= weight;
        let spec = deep_copy_function(module, target, &BTreeMap::new(), Some(target))?;
        let definition = module.function(spec)?.clone();
        let baked = *definition.params.get(position)?;
        let mut params = definition.params.clone();
        params.remove(position);
        prelude.push(module.add_statement(Statement::Let {
            result: baked,
            rhs: Rhs::Alias(spine_atom),
        }));
        prelude.extend(module.block(definition.body)?.statements.iter().copied());
        module.set_block_statements(definition.body, prelude);
        module.set_function(
            spec,
            Function {
                lineage: definition.lineage,
                debug_name: definition.debug_name,
                params,
                body: definition.body,
                role: definition.role,
                total: definition.total,
            },
        );

        self.memo.insert(key, spec);
        self.minted.entry(target).or_default().push(spec);

        self.fold_known(module, spec, target);
        Some(spec)
    }

    /// Fold what the baked spine decides in a minted body: take known match arms, read known projections, and re-specialize self-recursive calls whose spine folds to a literal. Iterates to a fixed point.
    fn fold_known(&mut self, module: &mut Module, spec: FunctionId, target: FunctionId) {
        loop {
            let def_index = definition_index(module);
            let mut progressed = false;
            for block in region_blocks(module, spec) {
                if self.reduce_block(module, &def_index, target, block) {
                    progressed = true;
                    break;
                }
            }
            if !progressed {
                break;
            }
        }
    }

    /// Apply the first available reduction in `block`.
    fn reduce_block(
        &mut self,
        module: &mut Module,
        def_index: &BTreeMap<ValueId, StatementId>,
        target: FunctionId,
        block: BlockId,
    ) -> bool {
        let Some(definition) = module.block(block) else {
            return false;
        };
        let statements = definition.statements.clone();
        for (index, &statement) in statements.iter().enumerate() {
            let Some(Statement::Let { result, rhs }) = module.statement(statement) else {
                continue;
            };
            let result = *result;
            match rhs {
                Rhs::MatchVariant {
                    family,
                    scrutinee,
                    arms,
                    default,
                } => {
                    let (constructor, payload) = match resolve_built(module, def_index, *scrutinee)
                    {
                        Some(Built::Construct(constructor, payload)) => (constructor, payload),
                        Some(Built::Product(..)) => {
                            end_unreachable(module, block, &statements[..index]);
                            return true;
                        }
                        None => continue,
                    };
                    let Some(built) = module.constructor(constructor) else {
                        continue;
                    };
                    if built.family != *family {
                        end_unreachable(module, block, &statements[..index]);
                        return true;
                    }
                    let (bindings, arm) =
                        match arms.iter().find(|arm| arm.constructor == constructor) {
                            Some(arm) => (arm.bindings.clone(), arm.block),
                            None => match default {
                                Some(block) => (Vec::new(), *block),
                                None => continue,
                            },
                        };
                    // An explicit arm's binding count is the verifier's guarantee; the default binds nothing, whatever the payload width.
                    if take_block(module, block, index, result, &bindings, &payload, arm) {
                        return true;
                    }
                }
                Rhs::Project {
                    schema,
                    product,
                    field,
                } => match resolve_built(module, def_index, *product) {
                    Some(Built::Product(built, fields)) if built == *schema => {
                        if let Some(atom) = fields.get(*field as usize).copied() {
                            module.set_statement(
                                statement,
                                Statement::Let {
                                    result,
                                    rhs: Rhs::Alias(atom),
                                },
                            );
                            return true;
                        }
                    }
                    Some(Built::Product(..) | Built::Construct(..)) => {
                        end_unreachable(module, block, &statements[..index]);
                        return true;
                    }
                    None => {}
                },
                Rhs::Apply {
                    callee: Atom::Function(callee),
                    arguments,
                } if *callee == target
                    && module
                        .function(target)
                        .is_some_and(|callee| callee.params.len() == arguments.len()) =>
                {
                    let arguments = arguments.clone();
                    if let Some((position, spine)) = spine_argument(module, def_index, &arguments)
                        && let Some(spec) = self.request(module, target, position, &spine)
                    {
                        let mut rewritten = arguments;
                        rewritten.remove(position);
                        module.set_statement(
                            statement,
                            Statement::Let {
                                result,
                                rhs: Rhs::Apply {
                                    callee: Atom::Function(spec),
                                    arguments: rewritten,
                                },
                            },
                        );
                        return true;
                    }
                }
                _ => {}
            }
        }
        false
    }
}

fn apply(
    module: &mut Module,
    minter: &Minter,
    rewrites: Vec<(StatementId, ValueId, FunctionId, usize)>,
) {
    for (statement, result, spec, position) in rewrites {
        let Some(Statement::Let {
            rhs: Rhs::Apply { arguments, .. },
            ..
        }) = module.statement(statement)
        else {
            continue;
        };
        let mut arguments = arguments.clone();
        if position >= arguments.len() {
            continue;
        }
        arguments.remove(position);
        module.set_statement(
            statement,
            Statement::Let {
                result,
                rhs: Rhs::Apply {
                    callee: Atom::Function(spec),
                    arguments,
                },
            },
        );
    }

    // Insert each target's specialization group right after its binding item.
    let installed = &minter.minted;
    let items = module.items().to_vec();
    let mut rebuilt = Vec::with_capacity(items.len() + installed.len());
    for item in items {
        rebuilt.push(item);
        if let Some(target) = binds_target(module, item, installed)
            && let Some(functions) = installed.get(&target)
        {
            rebuilt.push(module.add_functions(functions.clone()));
        }
    }
    module.set_items(rebuilt);
}

/// The target a one-member `Functions` item binds, when it has minted specializations.
fn binds_target(
    module: &Module,
    statement: StatementId,
    installed: &BTreeMap<FunctionId, Vec<FunctionId>>,
) -> Option<FunctionId> {
    match module.statement(statement) {
        Some(Statement::Functions { functions }) => match functions.as_slice() {
            [function] if installed.contains_key(function) => Some(*function),
            _ => None,
        },
        _ => None,
    }
}

/// What built a value a fold reads, with its fields: the two kinds a read of the spine tells apart.
enum Built {
    Construct(ConstructorId, Vec<Atom>),
    Product(ProductId, Vec<Atom>),
}

/// What built the value `atom` names, following aliases; `None` where that is no construction or product, or lies past [`MAX_SPINE_NODES`] aliases.
fn resolve_built(
    module: &Module,
    def_index: &BTreeMap<ValueId, StatementId>,
    atom: Atom,
) -> Option<Built> {
    let mut current = atom;
    for _ in 0..MAX_SPINE_NODES {
        let Atom::Value(value) = current else {
            return None;
        };
        let Some(Statement::Let { rhs, .. }) = module.statement(*def_index.get(&value)?) else {
            return None;
        };
        match rhs {
            Rhs::Construct {
                constructor,
                fields,
            } => return Some(Built::Construct(*constructor, fields.clone())),
            Rhs::Product { schema, fields } => {
                return Some(Built::Product(*schema, fields.clone()));
            }
            Rhs::Alias(inner) => current = *inner,
            _ => return None,
        }
    }
    None
}

/// End `block` after `kept`, the statements ahead of a read of a construction as a value of another kind: no run arrives at the read, so what follows it goes and the block is unreachable.
fn end_unreachable(module: &mut Module, block: BlockId, kept: &[StatementId]) {
    module.set_block_statements(block, kept.to_vec());
    module.set_block_terminator(block, Terminator::Unreachable);
}

/// Inline a decided branch block in place of the eliminating statement: bind the payload to the arm's binders, splice the arm's statements, and alias the result to the arm's returned atom. Declines an arm that exits or traps, leaving the eliminator for CPS.
fn take_block(
    module: &mut Module,
    block: BlockId,
    index: usize,
    result: ValueId,
    bindings: &[ValueId],
    payload: &[Atom],
    arm: BlockId,
) -> bool {
    let Some(arm_definition) = module.block(arm) else {
        return false;
    };
    let Terminator::Return(returned) = arm_definition.terminator else {
        return false;
    };
    let arm_statements = arm_definition.statements.clone();

    let mut inlined = Vec::new();
    for (&binder, &atom) in bindings.iter().zip(payload) {
        inlined.push(module.add_statement(Statement::Let {
            result: binder,
            rhs: Rhs::Alias(atom),
        }));
    }
    inlined.extend(arm_statements);
    inlined.push(module.add_statement(Statement::Let {
        result,
        rhs: Rhs::Alias(returned),
    }));

    let Some(definition) = module.block(block) else {
        return false;
    };
    let mut rebuilt = Vec::with_capacity(definition.statements.len() + inlined.len());
    for (position, &statement) in definition.statements.iter().enumerate() {
        if position == index {
            rebuilt.extend(inlined.iter().copied());
        } else {
            rebuilt.push(statement);
        }
    }
    module.set_block_statements(block, rebuilt);
    true
}

/// Every block a function region owns, descending through nested functions — unlike `control_blocks`, which stops at a nested function body.
fn region_blocks(module: &Module, root: FunctionId) -> Vec<BlockId> {
    let mut work = vec![root];
    let mut seen_functions = BTreeSet::new();
    let mut seen_blocks = BTreeSet::new();
    let mut blocks = Vec::new();
    while let Some(function) = work.pop() {
        if !seen_functions.insert(function) {
            continue;
        }
        let Some(definition) = module.function(function) else {
            continue;
        };
        for block in control_blocks(module, definition.body) {
            if !seen_blocks.insert(block) {
                continue;
            }
            blocks.push(block);
            let Some(definition) = module.block(block) else {
                continue;
            };
            for &statement in &definition.statements {
                match module.statement(statement) {
                    Some(Statement::Functions { functions }) => work.extend(functions),
                    Some(Statement::Rec { group }) => {
                        if let Some(group) = module.rec_group(*group) {
                            work.extend(&group.functions);
                        }
                    }
                    _ => {}
                }
            }
        }
    }
    blocks
}
