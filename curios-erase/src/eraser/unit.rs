//! The eraser's entry points: a unit's items erased through the certifier that certified them, each into a form at every assignment of the sorts it leaves open and on a budget restored for it; a unit over a baseline keeping the forms the baseline has; a program's entry erased into a fragment of its own and linked; and what each item read of the declarations around it, recorded for a later erasure to ask.

use {
    super::{Eraser, Outcome, Readings},
    crate::{
        Asked, AskedBy, AskedItems, AskedRecord, ErasedBaseline, ErasedForms, ErasedItem,
        ErasedOver, ErasedUnit, Erasures, Error, Part, Sorts, emitted, evaluate, link,
        mark_evaluations_total, reduced,
    },
    curios_abi::ForeignFunction,
    curios_cert::Reader,
    curios_common::{CompilerFault, grown},
    curios_surface::SyntaxRegistry,
    curios_tracing::{profile, sample},
    std::{
        borrow::Cow,
        cell::RefCell,
        collections::{BTreeMap, BTreeSet},
        rc::Rc,
        sync::Arc,
    },
};

/// Erase the entrypoint body into the entry block of a fragment of its own — [`erase_program`]'s tail. The program's own body owns what it mints, the same way an item owns what its body mints: the entry is emitted as `func/main`, so that is the name its lifted lambdas descend from. The verifier is the rejection point for the recursion the language does not admit, an evaluation cycle, and hands it back as the refusal; a malformed fragment is an erasure fault, which the verifier panics on rather than returning here.
///
/// An entry that is `handed` a host call is a function of it ([`erase_program`]), and what it answers of that call is what the program performs.
fn seal_entry(
    mut eraser: Eraser<'_>,
    context: &mut Reader,
    (body, expected): (&curios_core::Term, &curios_core::Term),
    handed: Option<&Arc<ForeignFunction>>,
) -> Result<ErasedItem, Error> {
    profile!("seal_entry");
    eraser.readings = Readings::default();
    eraser.builder.open_block();
    let outcome = eraser.with_owner("main".to_string(), |eraser| {
        eraser.walk(context, body, expected, None)
    })?;
    let outcome = match (outcome, handed) {
        (Outcome::Emitted(entry), Some(function)) => {
            let (description, performed) = eraser.handed(context, entry, expected, function)?;

            force_entry(
                &mut eraser,
                context,
                &performed,
                Outcome::Emitted(description),
            )?
        }
        (outcome, _) => force_entry(&mut eraser, context, expected, outcome)?,
    };
    let entry = eraser.seal(outcome);
    eraser.builder.set_entry(entry);

    eraser.into_erased(&[])
}

/// The entrypoint boundary: an `Io(T)` tail is a *description*, and the emitted `func/main` is the one place anything outside a description's own performance forces one, handing back what it yields — or the suspension it answers, surfaced for the host to wait on and advance ([`Eraser::yield_to_host`]).
///
/// Nothing else in the language may: there is no eliminator from `Io(T)` to `T`, which is what makes every term of non-`Io` type pure by typing. The force is type-directed rather than unconditional so a non-`Io` tail erases unforced — the erasure unit tests state such tails directly. What makes it mandatory in production is `curios-pipeline`, which checks an authored tail against `Io({})` and a test program's against a function answering one. A program's meaning is the effects its description performs, so the unit it yields is read by no host ([`ENTRY`](curios_abi::ENTRY)).
fn force_entry(
    eraser: &mut Eraser<'_>,
    context: &mut Reader,
    expected: &curios_core::Term,
    outcome: Outcome,
) -> Result<Outcome, Error> {
    let Outcome::Emitted(description) = outcome else {
        return Ok(outcome);
    };
    if !matches!(
        &*reduced(context, expected)?,
        curios_core::Subterm::Intrinsic(curios_core::Intrinsic::IoType(_))
    ) {
        return Ok(Outcome::Emitted(description));
    }

    let answer = emitted!(eraser.bind(
        None,
        curios_anf::Rhs::Apply {
            callee: description,
            arguments: Vec::new(),
        },
    ));

    Ok(Outcome::Emitted(eraser.yield_to_host(answer)))
}

/// A program erased and linked: one module holding what its entry reaches, and the functions of each linked item's evaluation.
#[derive(Debug)]
pub struct ErasedProgram {
    module: curios_anf::Module,
    /// Each function of a linked item's evaluation ([`curios_anf::Role::Evaluation`]), by the names that item declares. The entry declares none, and a performance or machinery is in none.
    evaluating: BTreeMap<curios_anf::FunctionId, Rc<[curios_core::Global]>>,
}

impl ErasedProgram {
    pub(crate) fn new(
        module: curios_anf::Module,
        evaluating: BTreeMap<curios_anf::FunctionId, Rc<[curios_core::Global]>>,
    ) -> Self {
        Self { module, evaluating }
    }

    /// Mark as total every function of the evaluation of an item whose every declared definition `certification` classifies `Total`, at every form — see [`curios_anf::Function::total`]. The certifier judged each definition at each assignment of its sorts, so its totality holds of each form; a group's members are judged as one, so a function of the group's item is marked only where all of them are total. A function of no item's evaluation keeps the conservative `false`: a performance, the machinery that runs one, and anything the entry erased to, which declares nothing a record classifies.
    ///
    /// Run on the linked program, once per record of what it was erased from: every unit's in scope and the entry's own. An item's definitions are its unit's, so one record classifies them all. Nothing reads the flag before the back half compiles what this leaves.
    ///
    /// **Asked by the names the program linked, never walked.** A record classifies every definition of its unit and a program links a few of them, so each linked item's names are asked of the record, and the record is read for what the program took of its unit.
    pub fn mark_total(&mut self, certification: &curios_core::Certification) {
        mark_evaluations_total(&mut self.module, &self.evaluating, certification);
    }

    /// The finished erased module — what the back half of the pipeline compiles.
    pub fn into_module(self) -> curios_anf::Module {
        self.module
    }
}

/// The span every erasure of a unit opens, [`erase_unit`]'s and [`erase_program`]'s.
pub const ERASE_UNIT: &str = "erase_unit";

/// The span erasure opens over each item, grouped by the item.
pub const ERASE_ITEM: &str = "erase_item";

/// Erase one unit's items, each into its forms, over what its scope erased to, reading each through a certifier over `lender`, the environment the walk that certified the unit left.
///
/// What every reading reads is the certifier's: the unit's definitions as its walk left them and the units in scope, each item read at each assignment of the sorts it leaves open, as the walk judged it. The items erase in the order the module stores them, every item after the items it reaches — so the erased form of every name an item uses is in hand when it is asked for.
///
/// **Over a `baseline`, the unit compiled over an earlier text of itself, an item is erased only where it must be**: it keeps the erased forms `baseline` has for it, the baseline's own and no copy of them, where its declaration is the baseline's and everything its erasure read there digests as it did (`over`), and every other is erased. The walk visits the items an edit could reach and no other; where the module is a version of the baseline's, the unit is a version of the baseline's unit. Over none the unit is compiled whole, and every item is erased.
///
/// **A unit and a program are erased by one walk, and only a program is linked.** The entry is not a unit's to carry: a program is its module and the term it closes with ([`Program`](curios_core::Program)), so [`erase_program`] runs this same walk, erases the entry at the type it states, which the walk that accepted it holds it to ([`Accepted`](curios_cert::Accepted)), and links what the entry reaches.
pub fn erase_unit(
    lender: &curios_cert::Lender<'_>,
    scope: Erasures<'_>,
    declarations: &curios_cert::Accepted<curios_core::Declarations>,
    baseline: Option<ErasedBaseline<'_>>,
    syntax: SyntaxRegistry,
) -> Result<ErasedUnit, Error> {
    profile!(ERASE_UNIT);
    grown(|| {
        let (declarations, certification) =
            (declarations.as_declarations(), declarations.certification());
        let over = baseline.map(|baseline| ErasedOver::new(baseline, declarations, scope));
        lender.certifier().read(|reader| {
            erase_items(
                (reader, lender),
                scope,
                (declarations, certification),
                over,
                syntax,
            )
        })
    })
}

/// [`erase_unit`] for a program: its module erased over its scope and `lender`, the environment the walk that certified the program left, its entry erased at the type it states, and the two linked with what they reach of the scope — the module whose `ErasedProgram::into_module` the back half compiles.
///
/// **A host call no declaration states is `handed` to the entry, and made here.** Such an entry is a function of the call, typed as the row states it, so both checkers judge it as a function like any other, and no declaration a program could name states the row. Erasure makes the function the call is, applies the entry to it and performs what that answers.
pub fn erase_program(
    lender: &curios_cert::Lender<'_>,
    scope: Erasures<'_>,
    program: &curios_cert::Accepted<curios_core::Program>,
    handed: Option<&Arc<ForeignFunction>>,
    syntax: SyntaxRegistry,
) -> Result<ErasedProgram, Error> {
    profile!(ERASE_UNIT);
    grown(|| {
        lender
            .certifier()
            .read(|reader| erase_and_link((reader, lender), scope, program, handed, syntax))
    })
}

/// [`erase_program`] through `reader`, a reader over `lender`.
pub fn erase_and_link(
    (reader, lender): (&mut Reader, &curios_cert::Lender<'_>),
    scope: Erasures<'_>,
    program: &curios_cert::Accepted<curios_core::Program>,
    handed: Option<&Arc<ForeignFunction>>,
    syntax: SyntaxRegistry,
) -> Result<ErasedProgram, Error> {
    let accepted = (&program.as_program().declarations, program.certification());
    let (body, type_) = program.entry();
    let own = erase_items((reader, lender), scope, accepted, None, syntax)?;
    let entry = {
        let externals = |name: &curios_core::Global, sorts: Sorts| {
            own.find(name, sorts).or_else(|| scope.find(name, sorts))
        };
        reader.restore_budget();
        // The entry stands under no scheme, so it is read under the empty context, as the certifier judged it (`check_entrypoint`), and not under what the item erased last assumed.
        reader.assume_universes(&curios_core::UniverseContext::empty());
        CompilerFault::during("the program's final term", || {
            seal_entry(
                Eraser::over(
                    &externals,
                    (&[], Sorts::NONE),
                    program.entry_withdrew(),
                    syntax,
                ),
                reader,
                (body, type_),
                handed,
            )
        })?
    };

    // The linked module is verified whole here.
    Ok(CompilerFault::during(
        "the whole program, as it is linked",
        || link(scope, &own, &entry),
    ))
}

/// Erase the items of `declarations`, the module its walk accepted beside the record that walk filed, in the order it stores them, each into its forms, but for those `over` keeps the baseline's erased forms of, which are not read. What erasing each item read is kept with the unit ([`AskedItems`]): of the declarations around it, their signatures and bodies through the certifier's reads, of each erased form it read how a name is bound in, and of each erased form its evaluation ran, the form whole.
///
/// **Over a baseline whose module this one is a version of, the unit begins as the baseline's**, every item standing where the baseline holds it with what its erasure read, and the walk visits the items an edit could reach alone ([`ErasedOver`]); over any other, it is made item by item.
pub fn erase_items(
    (reader, lender): (&mut Reader, &curios_cert::Lender<'_>),
    scope: Erasures<'_>,
    (declarations, certification): (&curios_core::Declarations, &curios_core::Certification),
    mut over: Option<ErasedOver<'_>>,
    syntax: SyntaxRegistry,
) -> Result<ErasedUnit, Error> {
    let shared = over.as_ref().and_then(|over| {
        over.changes()
            .map(|changes| (over.baseline(), changes.clone()))
    });
    let (mut unit, mut asked) = match &shared {
        Some((baseline, changes)) => {
            // What the baseline held where the module holds another item or none is taken out, names and all: every item the module holds anew is one the walk comes to, and one of the baseline's own is kept at the place the module holds it at.
            let mut unit = baseline.erased.version();
            for place in changes.replaced.iter().chain(&changes.removed) {
                unit.forget(*place, &baseline.core.items.names(*place));
            }

            (unit, baseline.erased.asked_items().clone())
        }
        None => (ErasedUnit::default(), AskedItems::default()),
    };
    if shared.is_some()
        && let Some(over) = &over
    {
        for name in over.lost() {
            asked.forget(name);
        }
    }
    let walk = match (&over, &shared) {
        (Some(over), Some(_)) => over.visited().collect::<Vec<_>>(),
        _ => declarations.items.places().collect(),
    };
    // The first name of each item erased here, whose trace is its own, and every other name such an item declares.
    let (mut made, mut others) = (Vec::new(), Vec::new());
    for place in walk {
        let item = &declarations.items[place];
        let names = item.declared_names();
        let kept = over.as_mut().and_then(|over| over.keep(place, item, &unit));
        let taken = match kept {
            Some(_) => None,
            None => over
                .as_ref()
                .and_then(|over| over.taken(place, item, &unit)),
        };
        let record = match (kept, taken) {
            (Some((held, trace)), _) => {
                unit.keep(place, item, held);
                if let Some(name) = names.first() {
                    asked.share(*name, trace);
                }
                continue;
            }
            (None, Some((held, record))) => {
                sample!("erase::taken", record.len());
                unit.keep(place, item, held);

                record
            }
            (None, None) => {
                // What erasing it runs at compile time is its own as well.
                let (erased, read) = CompilerFault::during(format!("`{}`", item.keyed()), || {
                    erase_forms((reader, lender), scope, &unit, certification, item, syntax)
                })?;
                // One sample for each item erased, with how much its erasure read.
                sample!("erase::asked", read.len());
                unit.push(place, item, erased);

                Rc::new(AskedRecord::new(read))
            }
        };
        made.extend(names.first().copied());
        // A record is filed under the first name, so one the baseline filed under another is an item this one now holds the name of.
        for name in names.iter().skip(1) {
            asked.forget(name);
            others.push(*name);
        }
        if let Some(name) = names.first() {
            asked.share(*name, record);
        }
    }
    // Who read what of the unit's records: the baseline's, with the edges of every item erased again, or no longer held, replaced.
    let readers = over.as_ref().map(|over| {
        let earlier = over.earlier();
        let mut readers = earlier.readers().clone();
        for name in made.iter().chain(&others).chain(over.lost()) {
            readers.replace(
                *name,
                earlier.asked(name).map(|held| &***held),
                asked.held(name).map(|held| &***held),
            );
        }

        readers
    });
    match (&over, &readers) {
        (Some(over), Some(readers)) => {
            revise_abroad(&mut asked, &unit, scope, over, &made, &others, readers);
        }
        _ => note_abroad(&mut asked, &unit, scope),
    }
    let unit = unit.asking(asked);

    Ok(match readers {
        Some(readers) => unit.reading(readers),
        None => unit,
    })
}

/// Record what erasing `unit`'s items read of declarations the unit does not hold, each part by the digest it has in `scope`: what a later erasure over this unit asks a read of another unit again by. What will not digest is recorded nowhere, and a read with no record does not stand.
fn note_abroad(asked: &mut AskedItems, unit: &ErasedUnit, scope: Erasures<'_>) {
    let parts = asked
        .records()
        .flat_map(|(_, record)| abroad_parts(record, unit, scope))
        .collect::<BTreeSet<_>>();
    for part in parts {
        if let Ok(digest) = scope.part_digest(part) {
            asked.record_abroad(part, digest);
        }
    }
}

/// [`note_abroad`] for an erasure over a baseline: the baseline's table, revised where an item was erased again or dropped. Each part an item erased again reads now is recorded, digested again where nothing was recorded of it or the unit declaring it moved, and taken out where it will not digest; each part an item erased again or dropped read before is taken out where no item reads it now; and each part of a name the unit declares now and the baseline did not is taken out. A part a kept form's erasure read of a unit that moved digests to what it did, or the form would have been erased again, so its record stands; and an erasure that erased and dropped nothing, in a scope that did not move, holds the baseline's table.
fn revise_abroad(
    asked: &mut AskedItems,
    unit: &ErasedUnit,
    scope: Erasures<'_>,
    over: &ErasedOver<'_>,
    made: &[curios_core::Global],
    others: &[curios_core::Global],
    readers: &AskedBy,
) {
    let earlier = over.earlier();
    if over.settled() && made.is_empty() && over.lost().is_empty() {
        asked.read_abroad_of(earlier.asked_items());
        return;
    }

    let read = made
        .iter()
        .filter_map(|name| asked.held(name))
        .flat_map(|record| abroad_parts(record, unit, scope))
        .collect::<BTreeSet<_>>();
    let dropped = made
        .iter()
        .chain(others)
        .chain(over.lost())
        .filter_map(|name| earlier.asked(name))
        .flat_map(|record| abroad_parts(record, unit, scope))
        .collect::<BTreeSet<_>>();
    // A name the unit declares now and the baseline did not is read of the unit, no other.
    let declared = over
        .declared_anew()
        .flat_map(|name| Part::ALL.into_iter().map(move |part| (name, part)));
    asked.revise_abroad_of(earlier.asked_items(), |abroad| {
        abroad.revised(
            read,
            dropped,
            declared,
            |(name, _)| !over.unmoved(name),
            |part| scope.part_digest(*part),
            |(name, part)| readers.asks(name, *part),
        )
    });
}

/// The parts `asked` reads of declarations `unit` does not hold, as the table of them records each: none of a declaration of a fixed unit.
fn abroad_parts<'t>(
    asked: &'t Asked,
    unit: &'t ErasedUnit,
    scope: Erasures<'t>,
) -> impl Iterator<Item = (curios_core::Global, Part)> + 't {
    asked
        .reads()
        .filter(move |(name, _)| unit.place(name).is_none() && scope.recorded(name))
}

/// Erase `item` into a form at each assignment of the sorts it leaves to its caller, each read at its assignment as the certifier judged it, with what erasing them asked between them.
fn erase_forms(
    (reader, lender): (&mut Reader, &curios_cert::Lender<'_>),
    scope: Erasures<'_>,
    unit: &ErasedUnit,
    certification: &curios_core::Certification,
    item: &curios_core::Item,
    syntax: SyntaxRegistry,
) -> Result<(ErasedForms, Asked), Error> {
    let names = item.declared_names();
    // A group is judged as one item, so each name of it is filed alike.
    let withdrew = names.iter().any(|name| certification.withdrew(name));
    let mut asked = Asking::of(&names);
    let mut forms = Vec::new();
    for sorts in Sorts::every(left_open(item)) {
        let erased_read = RefCell::new(Vec::new());
        let externals = |name: &curios_core::Global, sorts: Sorts| {
            erased_read.borrow_mut().push(*name);
            unit.find(name, sorts).or_else(|| scope.find(name, sorts))
        };
        reader.restore_budget();
        lender.take_reads();
        let erased = erase_item(
            reader,
            Eraser::over(&externals, (&names, sorts), withdrew, syntax),
            (item, sorts),
        )?;
        asked.read(lender.take_reads());
        for name in erased_read.take() {
            asked.note(name, Part::Binding);
        }
        // What the item's top-level statements compute is computed here, and its trace says what that ran whether or not it could be finished.
        let erased = match evaluate(scope, unit, (&erased, sorts)) {
            Some(evaluation) => {
                for name in &evaluation.ran {
                    asked.note(*name, Part::Forms);
                }
                match evaluation.erased {
                    Some(evaluated) => {
                        for (name, _) in evaluated.environment().imported_rows() {
                            asked.note(*name, Part::Binding);
                        }

                        evaluated
                    }
                    None => erased,
                }
            }
            None => erased,
        };
        forms.push(erased);
    }
    let forms = ErasedForms::of(forms)
        .unwrap_or_else(|error| panic!("an erased form failed to archive: {error}"));

    Ok((forms, asked.asked))
}

/// How many sorts `item` leaves to its caller: its definition's, its group's or its declaration's.
fn left_open(item: &curios_core::Item) -> usize {
    universe_context(item).quality_count
}

/// The universe context `item` is judged under.
fn universe_context(item: &curios_core::Item) -> &curios_core::UniverseContext {
    match item {
        curios_core::Item::Def(definition) => &definition.universe_context,
        curios_core::Item::Rec(rec) => rec.universe_context(),
        curios_core::Item::Nominal(nominals) => nominals.universe_context(),
        curios_core::Item::Foreign(foreign) => &foreign.universe_context,
    }
}

/// `item` at the assignment `sorts` of the sorts it leaves open, as the certifier judges it there: every term it holds read at the assignment, and no sort left. An item that leaves none, as it stands.
fn at_sorts(item: &curios_core::Item, sorts: Sorts) -> Cow<'_, curios_core::Item> {
    if sorts.is_none() {
        return Cow::Borrowed(item);
    }
    let qualities = sorts.qualities();

    Cow::Owned(match item {
        curios_core::Item::Def(definition) => curios_core::Item::Def(Box::new(
            definition_at_sorts(curios_core::Definition::clone(definition), sorts),
        )),
        curios_core::Item::Rec(rec) => {
            let mut at = rec.with_group(
                rec.group()
                    .map_members(|body| curios_core::instantiate_qualities(body, &qualities)),
            );
            at.universe_context_mut().quality_count = 0;

            curios_core::Item::Rec(at)
        }
        curios_core::Item::Foreign(foreign) => {
            let type_ = curios_core::instantiate_qualities(&foreign.type_(), &qualities);
            let universe_context = curios_core::UniverseContext {
                quality_count: 0,
                ..foreign.universe_context.clone()
            };

            curios_core::Item::Foreign(Box::new(curios_core::Foreign::of_type(
                foreign.name,
                universe_context,
                &type_,
            )))
        }
        // A declaration binds nothing of its own: what it makes is read at the assignment where it is erased.
        curios_core::Item::Nominal(_) => return Cow::Borrowed(item),
    })
}

/// `definition` at the assignment `sorts` of the sorts its item leaves open, as [`at_sorts`] reads its item.
fn definition_at_sorts(
    mut definition: curios_core::Definition,
    sorts: Sorts,
) -> curios_core::Definition {
    if sorts.is_none() {
        return definition;
    }
    let qualities = sorts.qualities();
    definition.type_ = curios_core::instantiate_qualities(&definition.type_, &qualities);
    definition.body = curios_core::instantiate_qualities(&definition.body, &qualities);
    definition.value_sort = definition.value_sort.map(|sort| curios_core::Sort {
        quality: sort
            .quality
            .instantiate(&qualities)
            .expect("an assignment states a sort for each parameter its declaration leaves open"),
        ..sort
    });
    definition.universe_context.quality_count = 0;

    definition
}

/// What erasing an item's forms asked, as it is asked: the certifier's reads of the declarations around it, read as the parts they are, and the erased forms it read. Nothing asked of a name the item declares is kept, as the item's own.
struct Asking<'a> {
    own: &'a [curios_core::Global],
    asked: Asked,
}

impl<'a> Asking<'a> {
    fn of(own: &'a [curios_core::Global]) -> Self {
        Self {
            own,
            asked: Asked::default(),
        }
    }

    fn note(&mut self, name: curios_core::Global, part: Part) {
        if !self.own.contains(&name) {
            self.asked.note(name, part);
        }
    }

    /// What the certifier read while erasure read through it.
    fn read(&mut self, reads: curios_core::Reads) {
        for name in reads.signatures {
            self.note(name, Part::Signature);
        }
        for name in reads.bodies {
            self.note(name, Part::Body);
        }
    }
}

/// Erase one item, at one assignment of its sorts, into a form of its own: on a budget restored for it and under the constraints its universe context states.
fn erase_item(
    reader: &mut Reader,
    mut eraser: Eraser<'_>,
    (item, sorts): (&curios_core::Item, Sorts),
) -> Result<ErasedItem, Error> {
    // One span a form of an item, grouped by the item, as elaboration's `declaration` is: a unit's items cost what their own shapes do, and one averaged row cannot say which an erasure spends on.
    profile!(ERASE_ITEM, group = &item.keyed());
    let at = at_sorts(item, sorts);
    reader.assume_universes(universe_context(&at));
    match &*at {
        curios_core::Item::Def(definition) => eraser.erase_definition(reader, definition)?,
        curios_core::Item::Rec(rec) => eraser.erase_rec_item(reader, rec)?,
        curios_core::Item::Foreign(foreign) => eraser.erase_foreign(reader, foreign)?,
        // A former is a type, which erases to nothing a term holds.
        curios_core::Item::Nominal(_) => {}
    }
    // A family's constructors are its item's: each is made of the family's entry, read at the item's sorts as its definitions are.
    for constructor in item.constructors() {
        let at_sorts = |term: &curios_core::Term| match sorts.is_none() {
            true => term.clone(),
            false => curios_core::instantiate_qualities(term, &sorts.qualities()),
        };
        eraser.erase_binding(
            reader,
            constructor.name,
            &at_sorts(&constructor.type_),
            &at_sorts(&constructor.body),
        )?;
    }
    let names = item.declared_names();
    // The row of each registry entry the item declares is registered here, whether or not anything of the item constructs or matches it: every other item holds the row as an import of this one.
    for name in &names {
        if reader.struct_decl(name).is_some() {
            eraser.struct_row(reader, (*name, Sorts::NONE))?;
        }
        if reader.induct_decl(name).is_some() {
            eraser.induct_family(reader, (*name, Sorts::NONE))?;
        }
    }

    eraser.into_erased(&names)
}
