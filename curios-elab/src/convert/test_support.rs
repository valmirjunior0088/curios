//! Fixtures the conversion suites share: names, a context, the `conv` entry point, the term shapes every file builds from, and the families and propositions a suite declares.
//!
//! `pub` in a private module: consumed by the sibling suites across `convert`, and nothing outside it.

use {
    crate::{convert::convert_under, *},
    curios_analysis::By,
    curios_common::Qualifier,
    curios_core::{
        Atom, Build, Constructors, Free, Global, GroundSort, InductDecl, InductParam, Intrinsic,
        Level, Nat, ReduceError, StructDecl, StructType, Subterm, Telescope, Term, UniverseContext,
        UniverseMetaId, UniverseParam, Universes, Variance,
    },
    curios_surface::SYNTAX,
    std::collections::BTreeSet,
};

/// A declaration's name, from the path a test writes. Fixture-only.
pub fn nominal(path: &str) -> Global {
    Global::Authored(Qualifier::from([path]))
}

pub fn context() -> Context<'static> {
    Context::new(100_000, SYNTAX)
}

/// Whether `this` and `that` convert where nothing says what type they have: two types, or two terms a fixture types by its frame alone.
pub fn conv(context: &mut Context, this: &Term, that: &Term) -> Result<bool, ReduceError> {
    convert_by(context, &By::Lookup, this, that)
}

/// Whether `this` and `that` convert, compared by `by`.
pub fn convert_by(
    context: &mut Context,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    let (binders, pairs) = (Binders::default(), Pairs::default());

    Ok(matches!(
        convert_under(context, &binders, &pairs, by, this, that)?,
        Outcome::Converts
    ))
}

/// Whether the levels of a declaration whose signature holds `interface` are consistent, where it closes.
pub fn closes(context: &mut Context, interface: BTreeSet<UniverseMetaId>) -> bool {
    let closed = context.finalize_universe_metas(
        &BTreeSet::new(),
        interface,
        BTreeSet::new(),
        BTreeSet::new(),
    );

    match closed {
        Ok(_) => true,
        Err(Error::UniverseInconsistency { .. }) => false,
        Err(error) => panic!("refused for something else than its levels: {error:?}"),
    }
}

/// Two terms of a type a lookup finds, as a pair a term awaits.
pub fn posed(this: &Term, that: &Term) -> Problem {
    Problem {
        by: By::Lookup,
        this: this.clone(),
        that: that.clone(),
        binders: Binders::default(),
        pairs: Pairs::default(),
        relation: Relation::Equal,
        flow: None,
    }
}

pub fn nat(n: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(n)))
}

/// Build a lambda whose argument domains are irrelevant to conversion (which compares only bodies); each parameter gets a placeholder `Type` domain.
pub fn func<const N: usize>(binders: [&Free; N], body: impl Into<Term>) -> Term {
    Term::func(
        binders.map(|binder| (*binder, Term::type_ground())),
        body.into(),
    )
}

/// A stand-in for a discharged bound. Congruence compares one at its *proposition*, where irrelevance discharges it without looking, so a fixture that only means to exercise the value operands supplies the same term on both sides.
pub fn qed() -> Term {
    Term::free_var(&Free::local(9_999, Some("qed")))
}

// === Spine inversion (contextual metavariables) =============================

pub fn nat_type() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

/// A nominal family with no constructor, at `sort` and over `indices`.
pub fn declare_family(
    context: &mut Context,
    path: &str,
    indices: Telescope<()>,
    sort: GroundSort,
) -> Global {
    register(context, path, indices, Vec::new(), sort)
}

/// A nominal family registered with `constructors`.
pub fn register(
    context: &mut Context,
    path: &str,
    indices: Telescope<()>,
    constructors: Vec<(Atom, InductParam)>,
    sort: GroundSort,
) -> Global {
    context
        .register_induct(
            &nominal(path),
            InductDecl::new(
                UniverseContext::empty(),
                Telescope::done(indices),
                constructors.try_into().unwrap(),
                sort,
                true,
            ),
        )
        .unwrap();

    nominal(path)
}

/// A struct type declared with `fields` and no parameter, for the goals that need a nominal type.
pub fn declare_struct(context: &mut Context, path: &str, fields: Telescope<()>) -> Term {
    context
        .register_struct(
            &nominal(path),
            StructDecl {
                universe_context: UniverseContext::empty(),
                arity: Telescope::done(fields),
                result_sort: GroundSort::Type(Level::zero()),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .unwrap();

    Term::from(Subterm::StructType(StructType {
        name: nominal(path),
        universes: Universes::default(),
        params: Vec::new(),
    }))
}

/// A nominal family at `Prop` with no constructor, for the goals that need a base proposition.
pub fn declare_proposition(context: &mut Context, path: &str) -> Term {
    context
        .register_induct(
            &nominal(path),
            InductDecl::new(
                UniverseContext::empty(),
                Telescope::done(Telescope::done(())),
                Constructors::default(),
                GroundSort::Prop(Level::zero()),
                true,
            ),
        )
        .unwrap();

    Term::induct_type(nominal(path), Vec::<Term>::new(), Vec::<Term>::new())
}

/// `induct Wrap.{u}(A: Type u): Type u` with no constructor, registered carrying `variance` for its one level.
pub fn declare_wrap(context: &mut Context, variance: Variance) {
    let carrier = context.fresh(Some("A"));
    let sort = GroundSort::Type(Level::param(UniverseParam(0)));

    context
        .register_induct(
            &nominal("Wrap"),
            InductDecl::new(
                UniverseContext {
                    parameter_count: 1,
                    quality_count: 0,
                    constraints: Vec::new(),
                },
                Telescope::build([(carrier, sort.clone().term())], Telescope::done(())),
                Constructors::default(),
                sort,
                true,
            )
            .with_variances(vec![variance]),
        )
        .unwrap();
}
