//! The sequence-usage census behind explication's settle insertion: which constructor and product fields hold values that are only ever *indexed* — read by position, length, window, peel, or map — and never re-grown or moved somewhere the census cannot see. The fact is recorded here, over the arena, keyed by the constructor or the product whose field it is: keyed by a width, it would be cross-poisoned by every unrelated tuple of that width. Explication spends the fact by settling the stores into a marked field, which is what lets a map's child arrays be flat without any library spelling; see the eagerness-by-demand record in `documentation/design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md`.
//!
//! **A shared product schema is no field at all.** Erasure interns one anonymous tuple row per width, `shared`, and every tuple of that arity answers to it whatever its fields hold — so a key over it is the cross-poisoning the paragraph above describes: a `(List, Nat, Nat)` read by index at one site and a `(Nat, Nat, Nat)` stored at another meet at `(schema, 0)`, and a settle inserted on a shared verdict would wrap the scalar and trap. A projection out of a shared row therefore records no read, and a store into one poisons the value stored, as every other place the census cannot follow per type does.
//!
//! The census follows exactly four shapes of indirection and no others: a computation-free alias; the answer of a block, which fares as what takes it fares, the result of the match it is an arm of or of each call of the function it is the body of, where known calls alone name that function, so that a field read through a function of the program's own is read as the field is; an argument of a saturated known call, which fares as the receiving parameter fares — without which every read would be poisoned, since the surface reaches `ListGet` through the `/sys/List/get` wrapper and an `Apply` is what a read looks like at this level — and a store back into a constructor or product field, which is safe exactly when that field is safe, because a persistent rebuild reads a field and stores it unchanged into the fresh construction, and poisoning that move would unmark every functional update in the program. The field dependencies resolve by a greatest fixpoint: every field starts safe, a hard poison demotes its field, and demotion propagates to the fields whose reads flow there, so a value escaping the safe system demotes everything on its path. Everything else — a closure call, a scrutinee, the answer of a function something holds as a value — poisons outright: where the value goes from there is written nowhere. Recursion is read coinductively: a value revisited during classification is assumed to hold, the same greatest-fixpoint reading. A field is settled only when it is safe *and* at least one of its own reads carries *list* evidence — a `List`-shaped use — so a field the program never reads is never settled for nothing.
//!
//! **What a field holds is its declaration's to say, never its reads'.** One field may hold a list at one type and bytes at another — a family's at a type parameter, a structure's whose type another of its fields decides — and a read at one of them says nothing of what is stored at the other. So a field is settled only where erasure recorded it as a list off its type (`FieldShape::List`); the reads say whether settling it pays.

use {
    curios_common::{ArenaId, recurse},
    std::collections::{BTreeMap, BTreeSet},
};

/// What one occurrence of a value asks of it, from the census's point of view.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum UseKind {
    /// An indexing-shaped `List` use — the evidence that both proves the value list-shaped and makes settling worthwhile.
    ListEvidence,
    /// An indexing-shaped packed-binary use: harmless, but no license to wrap the value in a list operation.
    Neutral,
    /// The value's fate is another value's: an alias result, or the parameter receiving it at a saturated known call.
    Alias(curios_anf::ValueId),
    /// Stored into a field: safe exactly when that field is safe, per the fixpoint.
    Stored(FieldKey),
    /// Anything else — growth, escape, or a shape the census does not follow.
    Poison,
}

/// One constructor or product field, the census's unit of verdict.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum FieldKey {
    Constructor(curios_anf::ConstructorId, usize),
    Product(curios_anf::ProductId, usize),
}

/// The census's verdicts: the constructor and product fields declared lists whose every read is indexing-shaped, with list evidence.
#[derive(Debug, Default)]
pub struct SequenceFacts {
    constructors: BTreeSet<(curios_anf::ConstructorId, usize)>,
    products: BTreeSet<(curios_anf::ProductId, usize)>,
}

impl SequenceFacts {
    pub fn indexed_only_constructor(
        &self,
        constructor: curios_anf::ConstructorId,
        field: usize,
    ) -> bool {
        self.constructors.contains(&(constructor, field))
    }

    pub fn indexed_only_product(&self, product: curios_anf::ProductId, field: usize) -> bool {
        self.products.contains(&(product, field))
    }
}

/// Walk the whole arena once: collect every value's uses and every field read, then mark the fields whose reads all hold.
pub fn sequence_census(module: &curios_anf::Module) -> SequenceFacts {
    let mut uses: BTreeMap<curios_anf::ValueId, Vec<UseKind>> = BTreeMap::new();
    let mut constructor_reads: BTreeMap<
        (curios_anf::ConstructorId, usize),
        Vec<curios_anf::ValueId>,
    > = BTreeMap::new();
    let mut product_reads: BTreeMap<(curios_anf::ProductId, usize), Vec<curios_anf::ValueId>> =
        BTreeMap::new();

    let mut record = |atom: &curios_anf::Atom, kind: UseKind| {
        if let curios_anf::Atom::Value(value) = atom {
            uses.entry(*value).or_default().push(kind);
        }
    };

    for statement in module.statements().iter().flatten() {
        let curios_anf::Statement::Let { result, rhs } = statement else {
            continue;
        };
        match rhs {
            curios_anf::Rhs::Alias(atom) => record(atom, UseKind::Alias(*result)),
            // A saturated known call hands each argument to a parameter, and the argument fares as that parameter fares — the deferral that sees through the `/sys` wrappers and the library's own indexing helpers. A closure callee resolves no parameter, so its arguments poison.
            curios_anf::Rhs::Apply { callee, arguments } => {
                let params = match callee {
                    curios_anf::Atom::Function(function) => Some(
                        module
                            .function(*function)
                            .expect("live function")
                            .params
                            .as_slice(),
                    ),
                    _ => None,
                };
                for (position, atom) in arguments.iter().enumerate() {
                    let kind = params
                        .and_then(|params| params.get(position))
                        .map(|&param| UseKind::Alias(param))
                        .unwrap_or(UseKind::Poison);
                    record(atom, kind);
                }
            }
            curios_anf::Rhs::Sequence {
                operation,
                operands,
            } => {
                for (position, atom) in operands.iter().enumerate() {
                    record(atom, sequence_use(*operation, position));
                }
            }
            curios_anf::Rhs::Intrinsic {
                intrinsic: curios_anf::Intrinsic::ListMap,
                operands,
            } => {
                for (position, atom) in operands.iter().enumerate() {
                    let kind = match position {
                        0 => UseKind::ListEvidence,
                        _ => UseKind::Poison,
                    };
                    record(atom, kind);
                }
            }
            curios_anf::Rhs::UnconsSequence {
                grain, scrutinee, ..
            } => {
                let kind = match grain {
                    curios_anf::SequenceGrain::List => UseKind::ListEvidence,
                    curios_anf::SequenceGrain::Bytes => UseKind::Neutral,
                };
                record(scrutinee, kind);
            }
            curios_anf::Rhs::MatchVariant {
                scrutinee, arms, ..
            } => {
                record(scrutinee, UseKind::Poison);
                for arm in arms {
                    for (field, &binding) in arm.bindings.iter().enumerate() {
                        constructor_reads
                            .entry((arm.constructor, field))
                            .or_default()
                            .push(binding);
                    }
                }
            }
            curios_anf::Rhs::Project {
                schema,
                product,
                field,
            } => {
                record(product, UseKind::Poison);
                if !shared(module, *schema) {
                    product_reads
                        .entry((*schema, *field as usize))
                        .or_default()
                        .push(*result);
                }
            }
            // A construction stores each atom into a field of the built value; the store is judged by the receiving field's own verdict.
            curios_anf::Rhs::Construct {
                constructor,
                fields,
            } => {
                for (field, atom) in fields.iter().enumerate() {
                    record(
                        atom,
                        UseKind::Stored(FieldKey::Constructor(*constructor, field)),
                    );
                }
            }
            curios_anf::Rhs::Product { schema, fields } => {
                for (field, atom) in fields.iter().enumerate() {
                    let kind = match shared(module, *schema) {
                        true => UseKind::Poison,
                        false => UseKind::Stored(FieldKey::Product(*schema, field)),
                    };
                    record(atom, kind);
                }
            }
            // Every other occurrence — a scalar operation, a cell, a foreign call, a dispatch scrutinee — moves the value somewhere this census does not follow.
            rhs => {
                for atom in rhs_atoms(rhs) {
                    record(atom, UseKind::Poison);
                }
            }
        }
    }

    // A block's answer fares as what takes it; one nothing is known to take, and an exit's operands, are poisoned like any other escape.
    let takers = takers(module);
    for (index, block) in module.blocks().iter().enumerate() {
        let Some(curios_anf::Block { terminator, .. }) = block else {
            continue;
        };
        match terminator {
            curios_anf::Terminator::Return(atom) => {
                match takers.get(&curios_anf::BlockId::from_index(index)) {
                    Some(takers) => {
                        for &taker in takers {
                            record(atom, UseKind::Alias(taker));
                        }
                    }
                    None => record(atom, UseKind::Poison),
                }
            }
            curios_anf::Terminator::Halt { operands, .. } => {
                for atom in operands {
                    record(atom, UseKind::Poison);
                }
            }
            curios_anf::Terminator::Unreachable => {}
        }
    }

    // Per-field verdicts before the fixpoint: poisoned outright, or holding with the evidence seen and the fields its reads flow into.
    let classifier = Classifier { uses: &uses };
    let mut verdicts: BTreeMap<FieldKey, Option<(bool, BTreeSet<FieldKey>)>> = BTreeMap::new();
    for (&(constructor, field), reads) in &constructor_reads {
        let key = FieldKey::Constructor(constructor, field);
        verdicts.insert(key, classifier.classify(reads));
    }
    for (&(product, field), reads) in &product_reads {
        let key = FieldKey::Product(product, field);
        verdicts.insert(key, classifier.classify(reads));
    }

    // The greatest fixpoint over field safety: a field is unsafe when its own reads poison or when they flow into an unsafe field; a field with no recorded reads is vacuously safe, since nothing observes what lands there.
    let mut unsafe_fields: BTreeSet<FieldKey> = verdicts
        .iter()
        .filter_map(|(key, verdict)| verdict.is_none().then_some(*key))
        .collect();
    loop {
        let demoted: Vec<FieldKey> = verdicts
            .iter()
            .filter_map(|(key, verdict)| match verdict {
                Some((_, deps))
                    if !unsafe_fields.contains(key)
                        && deps.iter().any(|dep| unsafe_fields.contains(dep)) =>
                {
                    Some(*key)
                }
                _ => None,
            })
            .collect();
        if demoted.is_empty() {
            break;
        }
        unsafe_fields.extend(demoted);
    }

    let mut facts = SequenceFacts::default();
    for (key, verdict) in verdicts {
        if let Some((true, _)) = verdict
            && !unsafe_fields.contains(&key)
            && shape_of(module, key) == curios_anf::FieldShape::List
        {
            match key {
                FieldKey::Constructor(constructor, field) => {
                    facts.constructors.insert((constructor, field));
                }
                FieldKey::Product(product, field) => {
                    facts.products.insert((product, field));
                }
            }
        }
    }
    facts
}

/// The values that take the answer of each block: the result of the statement the block is an arm of, and, of a function's body, the result of each of its calls. A function an operand or an answer names is held as a value, and may be called where nothing says so, so its body is not here.
fn takers(module: &curios_anf::Module) -> BTreeMap<curios_anf::BlockId, Vec<curios_anf::ValueId>> {
    let mut takers = BTreeMap::<_, Vec<_>>::new();
    let mut answered = BTreeMap::<curios_anf::FunctionId, Vec<_>>::new();
    let mut held = BTreeSet::new();
    let mut hold = |atoms: Vec<curios_anf::Atom>| {
        held.extend(atoms.into_iter().filter_map(|atom| match atom {
            curios_anf::Atom::Function(function) => Some(function),
            _ => None,
        }));
    };
    for statement in module.statements().iter().flatten() {
        let curios_anf::Statement::Let { result, rhs } = statement else {
            continue;
        };
        for block in rhs.sub_blocks() {
            takers.entry(block).or_default().push(*result);
        }
        match rhs {
            curios_anf::Rhs::Apply {
                callee: curios_anf::Atom::Function(function),
                arguments,
            } => {
                answered.entry(*function).or_default().push(*result);
                hold(arguments.clone());
            }
            rhs => hold(rhs.operands()),
        }
    }
    for block in module.blocks().iter().flatten() {
        hold(block.terminator.atoms());
    }
    for (function, results) in answered {
        if !held.contains(&function) {
            let body = module.function(function).expect("live function").body;
            takers.entry(body).or_default().extend(results);
        }
    }

    takers
}

/// The shape erasure recorded of the field `key` names, which a linked module holds for every field it reads.
fn shape_of(module: &curios_anf::Module, key: FieldKey) -> curios_anf::FieldShape {
    let (fields, field) = match key {
        FieldKey::Constructor(constructor, field) => (
            module
                .constructor(constructor)
                .map(|constructor| constructor.fields.as_slice()),
            field,
        ),
        FieldKey::Product(product, field) => (
            module
                .product(product)
                .map(curios_anf::ProductSchema::declared_fields),
            field,
        ),
    };

    fields
        .and_then(|fields| fields.get(field))
        .unwrap_or_else(|| panic!("{key:?} is read and its declaration has no such field"))
        .shape
}

/// Whether `schema` is the anonymous row every tuple of its width shares — the one product whose field keys name no type.
fn shared(module: &curios_anf::Module, schema: curios_anf::ProductId) -> bool {
    module.product(schema).expect("live product").is_shared()
}

/// How a value fares as operand `position` of `operation`: the carrier positions of the read forms are indexing-shaped, growth and construction poison every position, and a position a list could never occupy by typing is poisoned rather than reasoned about.
fn sequence_use(operation: curios_anf::SequenceOp, position: usize) -> UseKind {
    match (operation, position) {
        (curios_anf::SequenceOp::ListLen, 0)
        | (
            curios_anf::SequenceOp::ListGet
            | curios_anf::SequenceOp::ListSlice
            | curios_anf::SequenceOp::ListSet,
            0,
        ) => UseKind::ListEvidence,
        (curios_anf::SequenceOp::BytesLen | curios_anf::SequenceOp::BytesEql, _) => {
            UseKind::Neutral
        }
        (curios_anf::SequenceOp::BytesGet | curios_anf::SequenceOp::BytesSlice, 0) => {
            UseKind::Neutral
        }
        _ => UseKind::Poison,
    }
}

/// Every atom of a right-hand side, for the arms classified wholesale. `Apply` keeps an arm for exhaustiveness, though the census classifies it before reaching here.
fn rhs_atoms(rhs: &curios_anf::Rhs) -> Vec<&curios_anf::Atom> {
    match rhs {
        curios_anf::Rhs::Alias(atom) => vec![atom],
        curios_anf::Rhs::Apply { callee, arguments } => {
            std::iter::once(callee).chain(arguments.iter()).collect()
        }
        curios_anf::Rhs::Operation { operands, .. }
        | curios_anf::Rhs::Sequence { operands, .. }
        | curios_anf::Rhs::Cell { operands, .. }
        | curios_anf::Rhs::Box { operands, .. }
        | curios_anf::Rhs::Foreign { operands, .. }
        | curios_anf::Rhs::Intrinsic { operands, .. }
        | curios_anf::Rhs::Suspension { operands, .. } => operands.iter().collect(),
        curios_anf::Rhs::Product { fields, .. } | curios_anf::Rhs::Construct { fields, .. } => {
            fields.iter().collect()
        }
        curios_anf::Rhs::Project { product, .. } => vec![product],
        curios_anf::Rhs::MatchVariant { scrutinee, .. }
        | curios_anf::Rhs::SwitchBool { scrutinee, .. }
        | curios_anf::Rhs::Switch { scrutinee, .. }
        | curios_anf::Rhs::UnconsSequence { scrutinee, .. } => vec![scrutinee],
    }
}

struct Classifier<'a> {
    uses: &'a BTreeMap<curios_anf::ValueId, Vec<UseKind>>,
}

impl Classifier<'_> {
    /// `None` when any read poisons outright; otherwise whether the reads carry list evidence, and the fields they flow into, for the fixpoint to judge.
    fn classify(&self, reads: &[curios_anf::ValueId]) -> Option<(bool, BTreeSet<FieldKey>)> {
        let mut evidence = false;
        let mut deps = BTreeSet::new();
        let mut visited = BTreeSet::new();
        for &read in reads {
            let found = self.value_holds(read, &mut visited, &mut deps)?;
            evidence |= found;
        }
        Some((evidence, deps))
    }

    /// `None` when any use poisons; otherwise whether list evidence was seen, with the stored-into fields accumulated onto `deps`. `visited` guards the alias walk: a recursive function that hands its parameter on to itself closes a cycle, and a shared alias target is classified once.
    fn value_holds(
        &self,
        value: curios_anf::ValueId,
        visited: &mut BTreeSet<curios_anf::ValueId>,
        deps: &mut BTreeSet<FieldKey>,
    ) -> Option<bool> {
        if !visited.insert(value) {
            return Some(false);
        }
        let mut evidence = false;
        for kind in self.uses.get(&value).map(Vec::as_slice).unwrap_or(&[]) {
            match kind {
                UseKind::ListEvidence => evidence = true,
                UseKind::Neutral => {}
                // With room to recurse: an alias chain is as long as the program hands a value on.
                UseKind::Alias(result) => {
                    evidence |= recurse(|| self.value_holds(*result, visited, deps))?;
                }
                UseKind::Stored(field) => {
                    deps.insert(*field);
                }
                UseKind::Poison => return None,
            }
        }
        Some(evidence)
    }
}
