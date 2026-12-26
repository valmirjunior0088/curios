//! Naming a unit's witnesses, once its items are lowered.
//!
//! A `satisfy` declaration is anonymous, and the name the compiler gives it is what it witnesses: its module, the concept its signature applies and the key that signature is spelled at (`curios_core::WitnessId`). The key is read through the definitions a signature names, in any file of the unit, so it cannot be read where the witness is lowered: a witness is lowered under its place among its module's witnesses, and this pass gives every one whose signature spells a key its name before an item leaves the lowering.
//!
//! **A key is read off lowered forms alone**, the unit's and those of the units in scope: a `let` by its body, a group's member not at all, a concept's marks off its record entry's arity. A unit in scope is asked by name ([`PreparedText::written`]), so naming a witness reads the lowered form of each definition its signature names and of no other. How a declaration is written is the lowering's to say, so a witness's name is a function of the text in scope and of nothing that elaborated.
//!
//! **Every witness is named at every lowering that lowers anything.** Over a baseline as whole, one function names them all, those of a module the walk passed unentered among them ([`Baseline::passed_witnesses`](super::Baseline::passed_witnesses)). A key reads whatever its signature leads to, in this unit or in one before it, so no edit says which witnesses it renames, and nothing is kept to say it.
//!
//! **No lowered term names a witness** — one is reached by resolution, which is elaboration's — so a name changes in the tables that are keyed by it and nowhere else: the items, the unit's witness set, what each declaration minted, the import scope of each, and the binders a lint names.

use {
    super::{FlatItem, FlatLet},
    crate::PreparedText,
    curios_common::{Plicity, Qualifier},
    curios_surface::{Imports, KeyedAs, Keying, Lowered, Minted},
    std::collections::BTreeMap,
};

/// A name's declaration as a key reads it: its kind, and its body where it is a `let`'s.
pub type Keyed<'a> = (curios_core::Declared, Option<&'a Lowered>);

/// How `item` declares each of its names, as a key reads it: a `let` with its body, a group's members without theirs.
pub fn keyed_of(item: &FlatItem) -> Vec<(curios_core::Global, Keyed<'_>)> {
    match item {
        FlatItem::Let(let_) => vec![(
            let_.name,
            (let_.kind.declared(&let_.type_), Some(&let_.body)),
        )],
        // A member's body is closed over its group, which a key is not read through.
        FlatItem::Rec(lets) => lets
            .iter()
            .map(|let_| (let_.name, (let_.kind.declared(&let_.type_), None)))
            .collect(),
        FlatItem::Kept(rec) => rec
            .definitions()
            .iter()
            .map(|definition| {
                (
                    definition.name,
                    (definition.kind.declared(&definition.type_), None),
                )
            })
            .collect(),
        FlatItem::Nominal(nominals) => nominals
            .iter()
            .map(|nominal| (nominal.name, (nominal.entry.declared(), None)))
            .collect(),
        FlatItem::Foreign(held) => {
            vec![(held.foreign.name, (curios_core::Declared::Foreign, None))]
        }
    }
}

/// What a declaration is, as far as a key reads it: a type former, a definition with its body, or anything a key is not read through.
fn written(declared: Option<Keyed<'_>>) -> KeyedAs {
    match declared {
        Some((declared, body)) => KeyedAs::of(declared, body),
        None => KeyedAs::Opaque,
    }
}

/// How a unit's own declarations are read where a key names one: how each is written, and the marks of a concept's parameters, `None` for a name the unit does not declare, which is read as the units in scope declare it.
pub struct Own<'o> {
    pub written: &'o dyn Fn(&curios_core::Global) -> Option<Keyed<'o>>,
    pub marks: &'o dyn Fn(&curios_core::Global) -> Option<Option<Vec<Plicity>>>,
}

/// The name each witness of `lets` takes, by the name it holds, where that is another. A witness whose signature spells a concept and a key is named by them and its place among the witnesses its module declares ahead of it at that concept and key — none in a coherent unit; one whose signature spells none has the name it is lowered under, its place among all its module's.
///
/// `lets` holds each module's witnesses in the order they stand, and `scope` every unit in scope, in dependency order.
pub fn witness_names<'l>(
    lets: impl IntoIterator<Item = &'l FlatLet>,
    own: &Own<'_>,
    scope: &[&PreparedText],
) -> BTreeMap<curios_core::Global, curios_core::Global> {
    // A name the unit does not declare is read as the nearest unit in scope declares it.
    let read = |name: &curios_core::Global| {
        let declared = (own.written)(name)
            .or_else(|| scope.iter().rev().find_map(|earlier| earlier.written(name)));

        written(declared)
    };
    // A concept's parameters are its record entry's, whose arity states the mark each is declared under.
    let marks = |name: &curios_core::Global| -> Option<Vec<Plicity>> {
        let declared = |earlier: &PreparedText| match earlier.nominal(name)? {
            curios_core::Nominal::Concept { record, .. } => Some(record.arity.marks()),
            _ => None,
        };
        match (own.marks)(name) {
            Some(marks) => marks,
            None => scope.iter().rev().find_map(|earlier| declared(earlier)),
        }
    };
    let spelled = Keying {
        written: &read,
        marks: &marks,
    };

    let mut alike = BTreeMap::<(Qualifier, Qualifier, curios_core::WitnessKey), u32>::new();
    let mut declared = BTreeMap::<Qualifier, u32>::new();
    let mut names = BTreeMap::new();
    for witness in lets {
        if !matches!(witness.kind, curios_core::DefinitionKind::Witness) {
            continue;
        }
        let module = module_of(witness);
        // How many of the module's witnesses stand ahead of this one: of them all, and of those at its key.
        let ahead = |counted: &mut u32| {
            *counted += 1;
            *counted - 1
        };
        let among = ahead(declared.entry(module).or_default());
        let key = spelled
            .key(&witness.type_)
            // A concept is an authored declaration; a signature that applied anything else spelled none.
            .and_then(|(concept, key)| Some((concept.qualifier().copied()?, key)));
        let id = match key {
            Some((concept, key)) => curios_core::WitnessId::Spelled {
                concept,
                key,
                module,
                place: ahead(alike.entry((module, concept, key)).or_default()),
            },
            // The name one lowered now has already, and one kept that spelled a key takes back.
            None => curios_core::WitnessId::Unspelled {
                module,
                place: among,
            },
        };
        let name = curios_core::Global::Witness(id);
        if name != witness.name {
            names.insert(witness.name, name);
        }
    }

    names
}

/// The module declaring a witness, which its lowering wrote into the name it was lowered under.
fn module_of(witness: &FlatLet) -> Qualifier {
    match witness.name {
        curios_core::Global::Witness(id) => *id.module(),
        curios_core::Global::Authored(_) => {
            unreachable!("a witness is lowered under a witness's name")
        }
    }
}

/// Give each witness `names` holds the name it takes there ([`witness_names`]), in each table that holds the name it holds: the definitions `lets`, what each declaration minted and the import scope of each, as they stand once every item is lowered.
pub fn rename_witnesses<'l>(
    lets: impl IntoIterator<Item = &'l mut FlatLet>,
    minted: &mut Minted,
    imports: &mut Imports,
    names: &BTreeMap<curios_core::Global, curios_core::Global>,
) {
    if names.is_empty() {
        return;
    }
    let renamed = |name: curios_core::Global| names.get(&name).copied().unwrap_or(name);

    for let_ in lets {
        let_.name = renamed(let_.name);
    }
    // The names of one declaration share its minted entry, so they are renamed together (`Minted::rename`). One witness may take the name another held, its place among its module's moved, so every scope is taken under the name it was held by before any is placed under the one it takes.
    minted.rename(names);
    let held = names
        .keys()
        .map(|name| {
            let in_scope = imports.scoped(name);
            imports.forget(name);
            (*name, in_scope)
        })
        .collect::<Vec<_>>();
    for (name, in_scope) in held {
        if let Some(in_scope) = in_scope {
            imports.scope(renamed(name), in_scope);
        }
    }
}
