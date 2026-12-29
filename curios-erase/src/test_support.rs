//! Scaffolding for tests that read what erasure made: the families a unit's items declare, as each declaring item erased them, and the digest of every part a unit's items are read by.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, so no build that ships holds it. What it hands out is owned and names a family by its spelling, since a family's identity is its fragment's own and means nothing outside it.
//!
//! For this crate's tests alone, and gated to them, the fixtures its erasure suites share.

use crate::*;

#[cfg(test)]
use {
    curios_cert::{Closed, Environment, Making, Recheck},
    curios_common::{Qualifier, digest},
    curios_core::{Build, DEFAULT_BUDGET},
    curios_surface::SYNTAX,
    std::collections::BTreeSet,
};

/// A part of the declaration of a name: what a record notes a read as.
pub type NamedPart = (curios_core::Global, Part);

/// The digest of every part of every declaration `unit` holds: each signature, body and kind, how an item naming each name reads `erased`'s forms of it, and those forms whole, each beside the name and part it is of. What a unit records of a read: a unit held in hand and the same unit restored from a cabinet are read alike by a unit compiled over either only where these agree.
pub fn part_digests(
    unit: &dyn CertifiedUnit,
    erased: &ErasedUnit,
) -> Vec<(NamedPart, Result<Option<String>, String>)> {
    let declarations = unit.declarations();
    declarations
        .items
        .places()
        .flat_map(|place| declarations.items.names(place))
        .flat_map(|name| Part::ALL.map(|part| (name, part)))
        .map(|read| {
            let digest = match (read.1, erased.place(&read.0)) {
                (Part::Binding | Part::Forms, Some(at)) => erased_digest(erased, at, read),
                (Part::Binding | Part::Forms, None) => Ok(None),
                _ => declared_digest(unit, read),
            };

            (read, digest)
        })
        .collect()
}

/// A field of a constructor's row as its declaring item erased it: its shape, and for a field at a family, that family's name.
#[derive(Debug, Clone)]
pub struct ErasedField {
    pub shape: curios_anf::FieldShape,
    pub family: Option<String>,
}

/// A family a unit declares: its name, and each constructor's fields in the declaration's order.
#[derive(Debug, Clone)]
pub struct ErasedFamily {
    pub name: String,
    pub constructors: Vec<Vec<ErasedField>>,
}

/// The families `unit`'s items declare. Each is read off the fragment of the item that declares it, the one place its fields' shapes stand: a fragment that imports a family reads its name and each constructor's width and mask, and no shape.
pub fn declared_families(unit: &ErasedUnit) -> Vec<ErasedFamily> {
    unit.declared_families()
}

/// A declaration's name, from the path a test writes. Fixture-only.
#[cfg(test)]
pub fn nominal(path: &str) -> curios_core::Global {
    curios_core::Global::Authored(Qualifier::from([path]))
}

/// A binder no fixture spells, minted far above where the certifier mints: a process-wide counter keeps two in one test apart.
#[cfg(test)]
pub fn fresh(hint: Option<&str>) -> curios_core::Free {
    static MINTED: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1_000_000);

    curios_core::Free::local(
        MINTED.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
        hint,
    )
}

/// A unit the certifier judged from nothing and accepted: what a suite erases one through, and the unit erasure is handed.
#[cfg(test)]
pub struct Judged {
    recheck: Recheck,
    declarations: curios_core::Declarations,
    places: curios_core::Places,
    /// The names a suite says an arm was withdrawn in judging ([`Judged::noting`]).
    noted: BTreeSet<curios_core::Global>,
}

#[cfg(test)]
impl Judged {
    /// `unit`, judged with nothing in scope.
    ///
    /// # Panics
    ///
    /// Where the certifier refuses it: a fixture is certified, and is erased only as the certifier stated it.
    pub fn unit(unit: &curios_core::Declarations) -> Self {
        let mut recheck = Recheck::default();
        let declarations = recheck
            .judge(unit, Making::within(DEFAULT_BUDGET))
            .unwrap_or_else(|refused| panic!("the fixture is certified: {refused:?}"));

        Self {
            places: curios_core::Places::of(&declarations),
            recheck,
            declarations,
            noted: BTreeSet::new(),
        }
    }

    /// `edited`, a version of `earlier`'s module, judged with nothing in scope, each item the two share held where `earlier` holds it: a unit as a recompile over `earlier` leaves it.
    pub fn over(earlier: &Self, edited: &curios_core::Declarations) -> Self {
        let mut judged = Self::unit(edited);
        let changes = edited
            .items
            .changed_since(&earlier.declarations.items)
            .expect("the unit is a version of its baseline's");
        let mut declarations = edited.clone();
        for place in changes.replaced.into_iter().chain(changes.inserted) {
            let stated = judged.declarations.items[place].clone();
            declarations.items.replace(place, stated);
        }
        judged.places = curios_core::Places::of(&declarations);
        judged.declarations = declarations;

        judged
    }

    /// The declarations of `program`, judged with nothing in scope, and the term it closes with, judged over them.
    ///
    /// # Panics
    ///
    /// Where the certifier refuses either.
    pub fn program(program: &curios_core::Program) -> (Self, Closed) {
        let judged = Self::unit(&program.declarations);
        let closed = judged
            .recheck
            .close(&program.entrypoint, Making::within(DEFAULT_BUDGET))
            .unwrap_or_else(|refused| panic!("the fixture is certified: {refused:?}"));

        (judged, closed)
    }

    /// Everything judged, which each name of the unit is read by.
    pub fn environment(&self) -> &Recheck {
        &self.recheck
    }

    /// The same unit, said to have withdrawn an arm in judging the item that declares `name`, whatever judging it did.
    pub fn noting(mut self, name: curios_core::Global) -> Self {
        self.noted.insert(name);

        self
    }

    /// The digest of what `answer` spells of a name this unit declares.
    fn digested(
        &self,
        name: &curios_core::Global,
        answer: String,
    ) -> Result<Option<String>, String> {
        Ok(self.places.place(name).map(|_| digest(answer.as_bytes())))
    }
}

#[cfg(test)]
impl CertifiedUnit for Judged {
    fn declarations(&self) -> &curios_core::Declarations {
        &self.declarations
    }

    fn places(&self) -> &curios_core::Places {
        &self.places
    }

    fn owns(&self, item: &curios_core::Item) -> bool {
        let held = item
            .declared_names()
            .first()
            .and_then(|name| self.places.place(name))
            .map(|place| &self.declarations.items[place.item()]);

        held.is_some_and(|held| {
            curios_core::ItemRun::identity(held) == curios_core::ItemRun::identity(item)
        })
    }

    fn withdrew(&self, name: &curios_core::Global) -> bool {
        self.noted.contains(name) || self.recheck.withdrew(name)
    }

    fn withdrawing(&self) -> Vec<curios_core::Global> {
        self.declarations
            .items
            .iter()
            .flat_map(curios_core::Item::declared_names)
            .filter(|name| self.withdrew(name))
            .collect()
    }

    fn is_total(&self, name: &curios_core::Global) -> bool {
        self.recheck
            .signature(name)
            .is_some_and(|signature| signature.totality.is_total())
    }

    fn signature_digest(&self, name: &curios_core::Global) -> Result<Option<String>, String> {
        self.digested(name, format!("{:?}", self.recheck.signature(name)))
    }

    fn body_digest(&self, name: &curios_core::Global) -> Result<Option<String>, String> {
        self.digested(name, format!("{:?}", self.recheck.body(name)))
    }
}

/// `unit` certified with nothing in scope and erased through the environment that accepted it, as the driver erases a unit it compiles.
#[cfg(test)]
pub fn erase_alone(unit: &curios_core::Declarations) -> Result<ErasedUnit, Error> {
    erase_judged(&Judged::unit(unit), None)
}

/// `unit` erased with nothing in scope, over `baseline` where there is one.
#[cfg(test)]
pub fn erase_judged(
    unit: &Judged,
    baseline: Option<(&Judged, &ErasedUnit)>,
) -> Result<ErasedUnit, Error> {
    let dropped = BTreeSet::new();

    erase_unit(
        (unit.environment(), DEFAULT_BUDGET),
        Erasures::nothing(),
        unit,
        baseline.map(|(certified, erased)| ErasedBaseline {
            certified,
            erased,
            dropped: &dropped,
            moved: &[],
            candidates: None,
        }),
        SYNTAX,
    )
}

/// A reference to the top-level definition `path` names, at no levels: what elaboration leaves for one generalized over none. Fixture-only.
#[cfg(test)]
pub fn reference(path: &str) -> curios_core::Term {
    curios_core::Term::instance(
        curios_core::Global::Authored(Qualifier::from([path])),
        curios_core::Universes::default(),
    )
}

#[cfg(test)]
pub fn nat_lit(n: usize) -> curios_core::Term {
    curios_core::Term::intrinsic(curios_core::Intrinsic::Nat(curios_core::Nat::new(n)))
}

/// `value` as a member of a recursion not shown to end states it: a function of the carriers of effects it rests on, of which it has none. Fixture-only.
#[cfg(test)]
pub fn stated(value: curios_core::Term) -> Option<curios_core::Term> {
    let carriers: [(curios_core::Free, curios_core::Term); 0] = [];

    Some(curios_core::Term::func(carriers, value))
}

#[cfg(test)]
pub fn definition(
    name: &str,
    type_: curios_core::Term,
    body: curios_core::Term,
) -> curios_core::Item {
    curios_core::Item::Def(Box::new(curios_core::Definition {
        name: curios_core::Global::Authored(Qualifier::from([name])),
        kind: curios_core::DefinitionKind::Authored,
        universe_context: curios_core::UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_,
        body,
    }))
}

/// A program of `items` closing with `body`, at no stated type yet — see [`stating`].
#[cfg(test)]
pub fn module(items: Vec<curios_core::Item>, body: curios_core::Term) -> curios_core::Program {
    curios_core::Program {
        declarations: curios_core::Declarations {
            items: items.into(),
        },
        entrypoint: curios_core::Entrypoint { body, type_: None },
    }
}

/// `program` with its entry stating `type_`, which is what the entry's body is sealed at.
#[cfg(test)]
pub fn stating(program: &curios_core::Program, type_: curios_core::Term) -> curios_core::Program {
    let mut program = program.clone();
    program.entrypoint.type_ = Some(type_);
    program
}

/// `program` erased with nothing in scope, its entry stating `type_`.
#[cfg(test)]
pub fn try_erase(
    program: &curios_core::Program,
    type_: curios_core::Term,
) -> Result<curios_anf::Module, Error> {
    let (unit, closed) = Judged::program(&stating(program, type_));

    erase_program(
        (unit.environment(), DEFAULT_BUDGET),
        Erasures::nothing(),
        (&unit, &closed),
        None,
        SYNTAX,
    )
    .map(ErasedProgram::into_module)
}

#[cfg(test)]
pub fn erase(program: &curios_core::Program, type_: curios_core::Term) -> curios_anf::Module {
    try_erase(program, type_).expect("the program erases")
}

/// Every `Rhs` the erased module binds, in statement order. A test whose subject is what erasure *built* asks this rather than the printout: a spelling belongs to the printer, and an anchor on one can silently match nothing, where a missing shape here is a loud failure.
#[cfg(test)]
pub fn bound(module: &curios_anf::Module) -> impl Iterator<Item = &curios_anf::Rhs> {
    module
        .statements()
        .iter()
        .flatten()
        .filter_map(|statement| match statement {
            curios_anf::Statement::Let { rhs, .. } => Some(rhs),
            _ => None,
        })
}

/// A no-parameter single-field struct declaration — the classifier fixtures' newtype link.
#[cfg(test)]
pub fn newtype_struct(field: &str, type_: curios_core::Term) -> curios_core::StructDecl {
    let f = fresh(Some(field));
    curios_core::StructDecl {
        universe_context: curios_core::UniverseContext::empty(),
        arity: curios_core::Telescope::done(curios_core::Telescope::build([(f, type_)], ())),
        result_sort: curios_core::GroundSort::Type(curios_core::Level::zero()),
        rep_public: true,
        polarities: Vec::new(),
        variances: Vec::new(),
    }
}

#[cfg(test)]
pub fn struct_type_of(name: &str) -> curios_core::Term {
    curios_core::Term::from(curios_core::Subterm::StructType(curios_core::StructType {
        name: nominal(name),
        universes: curios_core::Universes::default(),
        params: Vec::new(),
    }))
}

/// The parameter count of the function `atom` is, where it is one `module` defines.
#[cfg(test)]
pub fn arity(module: &curios_anf::Module, atom: curios_anf::Atom) -> Option<usize> {
    let curios_anf::Atom::Function(function) = atom else {
        return None;
    };

    module
        .function(function)
        .map(|function| function.params.len())
}
