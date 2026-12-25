//! Scaffolding other crates' suites build Core fixtures with.
//!
//! A namespace rather than a root export, for `curios-native`'s `test_support` reason: a call through `curios_core::test_support` says at its use site that the caller reached for scaffolding rather than product API. The path is the warning label.
//!
//! **Behind `test-support`, not `#[cfg(test)]`.** The callers are other crates' suites, and that cfg is set only while *this* crate is its own test harness — so a `cfg(test)` item would be invisible to them. The gate is also what keeps a shape no compiler stage produces out of every build that ships.

mod machine;
pub use machine::{MachineHost, binder, bytes, bytes_type, nat, nat_type, non_tail, tail_fold};

use {
    crate::*,
    curios_common::{Plicity, Qualifier},
    curios_num::Rounding,
    std::{
        collections::{BTreeMap, BTreeSet},
        rc::Rc,
    },
};

/// The recursion of `members`, declared under names of `module` as their labels hint them and stating that it descends where `descends`, as elaboration writes one whose recursion does; and `tail` with each member's label read as its name. What a fixture that unfolds a member is built with: the names mean something once its checker holds the recursion.
pub fn recursing(
    module: &str,
    descends: bool,
    members: impl IntoIterator<Item = RecMember<Free, Term>>,
    tail: impl Into<Term>,
) -> (Recursion, Term) {
    let members = members.into_iter().collect::<Vec<_>>();
    let names = members
        .iter()
        .map(|member| {
            let hint = member
                .label
                .hint()
                .expect("a member's label hints its name");

            Global::Authored(Qualifier::from([module, hint]))
        })
        .collect::<Rc<[_]>>();
    let named = members
        .iter()
        .zip(names.iter())
        .map(|(member, name)| (member.label, Term::instance(*name, Universes::default())))
        .collect::<Vec<_>>();
    let recursion = Recursion::new(names, RecGroup::closing(members).stating(descends));

    (recursion, tail.into().substitute(&named))
}

/// The case of a family of `params` parameters whose whole signature is `signature`, its binders under `plicities`: its leading `params` binders the family's parameters, which the case holds no type of, and the rest its payload. How a fixture written as a constructor's whole signature builds a case.
pub fn case(
    params: usize,
    signature: Telescope<Vec<Term>>,
    plicities: Vec<Plicity>,
) -> InductParam {
    let marked = signature.with_marks(&plicities);
    let mut cursor = marked.cursor();
    let mut binders = Vec::new();
    for _ in 0..params {
        let Entry { hint, .. } = cursor
            .entry()
            .expect("a signature leads with its family's parameters");
        let binder = fresh(hint);
        cursor.advance(Term::free_var(&binder));
        binders.push(binder);
    }

    InductParam::over(&binders.iter().collect::<Vec<_>>(), cursor.rest())
}

/// The formers stored at one place, each after the formers of the families its entry reaches, as the order a unit is stored in has them: a walk files what it computes of a family as it accepts it, and reads the next family's entry by what it filed. Two that reach each other keep the order they came in.
fn after_what_each_reaches(mut pending: Vec<(Global, BTreeSet<Global>, Item)>) -> Vec<Item> {
    let mut stored = Vec::with_capacity(pending.len());
    while !pending.is_empty() {
        let next = (0..pending.len())
            .find(|&at| {
                pending
                    .iter()
                    .enumerate()
                    .all(|(other, (name, ..))| other == at || !pending[at].1.contains(name))
            })
            .unwrap_or(0);
        stored.push(pending.remove(next).2);
    }

    stored
}

/// `definitions` declaring each of `inducts`, `structs` and `concepts`, each a nominal item of its own ([`Item::Nominal`]): in place of the item of the module holding a definition of its name, a group's whole where every member is one, and otherwise stored as a module stores an item ([`Definitions::ordered`]): after the items its entry names, so ahead of the module's own or just past the last of them it reaches. A concept takes the record `structs` holds under its name.
///
/// How a fixture that names a registry entry builds its module: an entry is held by a nominal item and by nothing else, so a fixture that wants one is handed the item that holds it, its former made of it.
pub fn declaring(
    definitions: Definitions,
    inducts: impl IntoIterator<Item = (Global, InductDecl)>,
    structs: impl IntoIterator<Item = (Global, StructDecl)>,
    concepts: impl IntoIterator<Item = (Global, ConceptDecl)>,
) -> Definitions {
    let mut records = structs.into_iter().collect::<BTreeMap<_, _>>();
    let mut entries = BTreeMap::new();
    for (name, concept) in concepts {
        let record = records
            .remove(&name)
            .expect("a concept is declared with the record its witnesses are values of");
        entries.insert(name, Nominal::Concept { concept, record });
    }
    entries.extend(
        records
            .into_iter()
            .map(|(name, record)| (name, Nominal::Struct(record))),
    );
    for (name, declaration) in inducts {
        let earlier = entries.insert(name, Nominal::Inductive(declaration));
        assert!(
            earlier.is_none(),
            "{} is declared by one entry",
            name.faithful()
        );
    }

    let mut items = definitions.items.to_vec();
    for item in &mut items {
        let names = item.declared_names();
        if !names.iter().any(|name| entries.contains_key(name)) {
            continue;
        }
        let held = names
            .iter()
            .map(|name| Some((*name, entries.remove(name)?)))
            .collect::<Option<Vec<_>>>()
            .expect("a group stating an entry states one for every member");
        *item = Item::Nominal(Nominals::new(held));
    }
    // Each former by the place it is stored ahead of: a walk takes the items as they come, and an entry may name a definition the module holds.
    let mut formers: BTreeMap<usize, Vec<(Global, BTreeSet<Global>, Item)>> = BTreeMap::new();
    for (name, nominal) in entries {
        let reach = nominal.reaches();
        let place = items
            .iter()
            .rposition(|item| {
                item.declared_names()
                    .into_iter()
                    .any(|declared| reach.contains(&declared))
            })
            .map_or(0, |last| last + 1);
        let item = Item::Nominal(Nominals::new(vec![(name, nominal)]));
        formers.entry(place).or_default().push((name, reach, item));
    }
    let mut stored = Vec::new();
    for (place, item) in items.into_iter().enumerate() {
        stored.extend(after_what_each_reaches(
            formers.remove(&place).unwrap_or_default(),
        ));
        stored.push(item);
    }
    stored.extend(formers.into_values().flat_map(after_what_each_reaches));

    Definitions {
        items: stored.into(),
    }
}

/// A binder no fixture spells: the reduction suites name their symbols by small indices, so one minted far above them aliases none, and a process-wide counter keeps two openings in one test apart.
pub fn fresh(hint: Option<&str>) -> Free {
    static MINTED: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1_000_000);

    Free::local(
        MINTED.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
        hint,
    )
}

/// How a suite spells one of the comparison intrinsics, paired at its use site with the symbol to name it by: the grids that hold a verdict to the carrier's values range over the four relations, and a bare function type among them reads as the shape of the roster rather than as one relation.
pub type Relation = fn(Term, Term) -> Intrinsic;

/// A reducer that folds intrinsics all the way down, for the gates that must *evaluate* a rebuilt term rather than inspect its shape. `reduce_intrinsic` already reduces its own operands through this seam, so one pass suffices for the terms the suites build.
pub struct Folding;

impl Reducer for Folding {
    fn member(&self, _name: &Global, _universes: &Universes) -> Option<Member> {
        None
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        match &*term {
            Subterm::Intrinsic(intrinsic) => Ok(reduce_intrinsic(self, intrinsic)?.into()),
            _ => Ok(term),
        }
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.reduce(term)
    }

    /// Unbudgeted: these gates are about what a fold *decides*, and a limit would only decide it a second time.
    fn spend(&mut self, _cost: Cost) -> Result<(), ReduceError> {
        Ok(())
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        fresh(hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        None
    }

    fn equations_in_force(&self) -> bool {
        false
    }
}

/// Constructors for [`Intrinsic`] operations no judgment ever builds.
impl Intrinsic {
    /// A `NatDiv` node from anything term-shaped.
    pub fn nat_div<F, S, P>(left: F, right: S, non_zero: P) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
        P: Into<Term>,
    {
        Self::NatDiv {
            dividend: left.into(),
            divisor: right.into(),
            non_zero: non_zero.into(),
        }
    }

    /// A `NatRem` node from anything term-shaped.
    pub fn nat_rem<F, S, P>(left: F, right: S, non_zero: P) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
        P: Into<Term>,
    {
        Self::NatRem {
            dividend: left.into(),
            divisor: right.into(),
            non_zero: non_zero.into(),
        }
    }

    /// An `IntEql` node from anything term-shaped.
    pub fn int_eql<F, S>(left: F, right: S) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
    {
        Self::IntEql(left.into(), right.into())
    }

    /// An `IntAdd` node from anything term-shaped.
    pub fn int_add<F, S>(left: F, right: S) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
    {
        Self::IntAdd(left.into(), right.into())
    }

    /// An `IntSub` node from anything term-shaped.
    pub fn int_sub<F, S>(left: F, right: S) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
    {
        Self::IntSub(left.into(), right.into())
    }

    /// An `IntMul` node from anything term-shaped.
    pub fn int_mul<F, S>(left: F, right: S) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
    {
        Self::IntMul(left.into(), right.into())
    }

    /// An `IntDiv` node from anything term-shaped.
    pub fn int_div<F, S, P>(left: F, right: S, non_zero: P) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
        P: Into<Term>,
    {
        Self::IntDiv {
            dividend: left.into(),
            divisor: right.into(),
            non_zero: non_zero.into(),
        }
    }

    /// An `IntRem` node from anything term-shaped.
    pub fn int_rem<F, S, P>(left: F, right: S, non_zero: P) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
        P: Into<Term>,
    {
        Self::IntRem {
            dividend: left.into(),
            divisor: right.into(),
            non_zero: non_zero.into(),
        }
    }

    /// A `FltMul` node rounded in `rounding`, from anything term-shaped.
    pub fn flt_mul<F, S>(rounding: Rounding, left: F, right: S) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
    {
        Self::FltMul(rounding, left.into(), right.into())
    }

    /// A `FltNeg` node from anything term-shaped.
    pub fn flt_neg<T>(inner: T) -> Self
    where
        T: Into<Term>,
    {
        Self::FltNeg(inner.into())
    }

    /// A `FltFma` node, `a · b + c` rounded once in `rounding`, from anything term-shaped.
    pub fn flt_fma<A, B, C>(rounding: Rounding, a: A, b: B, c: C) -> Self
    where
        A: Into<Term>,
        B: Into<Term>,
        C: Into<Term>,
    {
        Self::FltFma(rounding, a.into(), b.into(), c.into())
    }

    /// A `FltRoundIntegral` node in `rounding`, from anything term-shaped.
    pub fn flt_round_integral<T>(rounding: Rounding, inner: T) -> Self
    where
        T: Into<Term>,
    {
        Self::FltRoundIntegral(rounding, inner.into())
    }

    /// A `FltDiv` node rounded in `rounding`, from anything term-shaped.
    pub fn flt_div<F, S>(rounding: Rounding, left: F, right: S) -> Self
    where
        F: Into<Term>,
        S: Into<Term>,
    {
        Self::FltDiv(rounding, left.into(), right.into())
    }

    /// A `NatToInt` conversion node from anything term-shaped.
    pub fn nat_to_int<T>(inner: T) -> Self
    where
        T: Into<Term>,
    {
        Self::NatToInt(inner.into())
    }

    /// A `NatToByte` conversion node from anything term-shaped, with the proof that its operand is below `256`.
    pub fn nat_to_byte<T, P>(nat: T, below: P) -> Self
    where
        T: Into<Term>,
        P: Into<Term>,
    {
        Self::NatToByte {
            nat: nat.into(),
            below: below.into(),
        }
    }
}

/// Case splits other crates' suites build, which no judgment does.
impl Term {
    /// The intrinsic eliminator of a nominal inductive with an explicit `| _ =>` catch-all ([`Cases::Induct`]'s `default`): the enumerated arms of `family` plus a binding-free default standing in for every other constructor tag. The dispatching analogue of [`BuildMatch::induct_match`], mirroring how [`Build::switch`] relates to [`BuildMatch::nat_match`].
    pub fn induct_match_default<H, G, I, A, B, D>(
        family: Global,
        head: H,
        goal: G,
        cases: I,
        default: D,
    ) -> Self
    where
        H: Into<Term>,
        G: Into<Term>,
        I: IntoIterator<Item = (A, Vec<Free>, B)>,
        A: Into<Atom>,
        B: Into<Term>,
        D: Into<Term>,
    {
        Self::induct_match_marked(
            family,
            head,
            goal,
            cases.into_iter().map(|(atom, binders, body)| {
                let marked = binders
                    .into_iter()
                    .map(|label| (Plicity::Explicit, label))
                    .collect::<Vec<_>>();
                (atom, marked, body)
            }),
            Some(default.into()),
        )
    }

    /// Build the `List` case split ([`Carrier::List`]) at `goal`: the element type `elem`, an empty arm, and a cons arm closed over `cons_binders`, `(head, tail)`.
    pub fn list_match<H, G, EL, EC, CC>(
        head: H,
        elem: EL,
        goal: G,
        empty_case: EC,
        cons_binders: &[&Free; 2],
        cons_case: CC,
    ) -> Self
    where
        H: Into<Term>,
        G: Into<Term>,
        EL: Into<Term>,
        EC: Into<Term>,
        CC: Into<Term>,
    {
        match_at(
            head.into(),
            goal.into(),
            Cases::FreeMonoid {
                carrier: Carrier::List {
                    elem: elem.into(),
                    empty_case: empty_case.into(),
                    cons_case: Scope::close(Two, cons_binders, cons_case.into()),
                },
            },
        )
    }

    /// Build the `Bytes` case split ([`Carrier::Bytes`]) at `goal`: an empty arm plus a cons arm closed over `cons_binders`, `(head, tail)`.
    pub fn bytes_match<H, G, EC, CC>(
        head: H,
        goal: G,
        empty_case: EC,
        cons_binders: &[&Free; 2],
        cons_case: CC,
    ) -> Self
    where
        H: Into<Term>,
        G: Into<Term>,
        EC: Into<Term>,
        CC: Into<Term>,
    {
        match_at(
            head.into(),
            goal.into(),
            Cases::FreeMonoid {
                carrier: Carrier::Bytes {
                    empty_case: empty_case.into(),
                    cons_case: Scope::close(Two, cons_binders, cons_case.into()),
                },
            },
        )
    }
}

/// A match node at `goal`, as `Term`'s own builders make one.
fn match_at(head: Term, goal: Term, cases: Cases) -> Term {
    Term::from(Subterm::Match(Match { head, goal, cases }))
}

/// The match builders a suite writes a match by, where production writes each payload binder's plicity as its pattern states it.
pub trait BuildMatch: Build {
    /// Build the intrinsic eliminator of `family`, a nominal inductive ([`Cases::Induct`]), at `goal`: one arm per constructor tag, each closed over its payload binders, every one explicit.
    fn induct_match<H, G, I, A, B>(family: Global, head: H, goal: G, cases: I) -> Self
    where
        H: Into<Self>,
        G: Into<Self>,
        I: IntoIterator<Item = (A, Vec<Free>, B)>,
        A: Into<Atom>,
        B: Into<Self>,
    {
        Self::induct_match_marked(
            family,
            head,
            goal,
            cases.into_iter().map(|(atom, binders, body)| {
                let marked = binders
                    .into_iter()
                    .map(|binder| (Plicity::Explicit, binder))
                    .collect::<Vec<_>>();
                (atom, marked, body)
            }),
            None,
        )
    }

    /// Build the `Nat` case split ([`Carrier::Nat`]) at `goal`: a zero arm plus a successor arm closed over its predecessor.
    fn nat_match<H, G, ZC, SC>(
        head: H,
        goal: G,
        zero_case: ZC,
        pred_binder: &Free,
        succ_case: SC,
    ) -> Self
    where
        H: Into<Self>,
        G: Into<Self>,
        ZC: Into<Self>,
        SC: Into<Self>,
    {
        Self::from(Subterm::Match(Match {
            head: head.into(),
            goal: goal.into(),
            cases: Cases::FreeMonoid {
                carrier: Carrier::Nat {
                    empty_case: zero_case.into(),
                    cons_case: Scope::close(One, &[pred_binder], succ_case.into()),
                },
            },
        }))
    }
}

impl<T: Build> BuildMatch for T {}
