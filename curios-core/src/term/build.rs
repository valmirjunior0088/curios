//! The constructors of Core's shapes, stated once for every term built from Core's node ([`Build`]): [`Term`](crate::Term), and the term lowering writes above this crate. A constructor admits nothing: it builds a node from its parts, and what the node means is the judgments'.

use {
    crate::{
        Apply, Argument, Atom, Carrier, Cases, Field, Foreign, Free, Func, FuncType, Global,
        InductArm, InductType, Instance, Intrinsic, Keyed, Keys, Labelled, Let, LetBinding, Level,
        Many, Match, Metavar, MetavarId, MetavarOrigin, MetavarSpine, One, Proj, Quality, Rec,
        RecGroup, Scope, Shaped, Sort, Struct, StructType, Subterm, Telescope, Tuple, TupleType,
        Universes, Var, Variant,
    },
    curios_abi::ForeignFunction,
    curios_common::Plicity,
    curios_num::Natural,
    std::{
        collections::{BTreeMap, HashMap},
        sync::Arc,
    },
};

/// The builders of Core's shapes, each a provided method stated once over `Self`, the term it builds: every term built from Core's node has them, so [`Term`](crate::Term) and the lowered term build each shape by one text.
pub trait Build: Shaped + From<Subterm<Self>> {
    /// Ground `Type 0`, used only where the calculus requires that exact universe (intrinsic carriers and the type of `Prop`).
    fn type_ground() -> Self {
        Self::type_at(Level::zero())
    }

    /// `Type` at a known internal level.
    fn type_at(level: Level) -> Self {
        Self::from(Subterm::Sort(Sort {
            quality: Quality::Type,
            level,
        }))
    }

    /// Ground `Prop 0`, the level of a decided proposition.
    fn prop() -> Self {
        Self::prop_at(Level::zero())
    }

    /// `Prop` at a known internal level.
    fn prop_at(level: Level) -> Self {
        Self::from(Subterm::Sort(Sort {
            quality: Quality::Prop,
            level,
        }))
    }

    /// The sort of `quality` at a known internal level: [`Self::type_at`] and [`Self::prop_at`] for the two a program writes, and the one spelling of a sort whose quality is open.
    fn sort_at(quality: Quality, level: Level) -> Self {
        Self::from(Subterm::Sort(Sort { quality, level }))
    }

    /// An intrinsic term — any literal or intrinsic operation that converts into [`Intrinsic`].
    fn intrinsic<P: Into<Intrinsic<Self>>>(intrinsic: P) -> Self {
        Self::from(Subterm::Intrinsic(intrinsic.into()))
    }

    /// A host call against the ABI row `function` describes, which the `foreign` declaration `declared` states.
    fn foreign(function: Arc<ForeignFunction>, declared: Global, args: Vec<Self>) -> Self {
        Self::from(Subterm::Foreign(Foreign {
            function,
            declared,
            arguments: args,
        }))
    }

    /// A variable occurrence. External callers can only build free variables ([`Var::free`]); bound ones are the scope machinery's business.
    fn var(var: Var) -> Self {
        Self::from(Subterm::Var(var))
    }

    fn free_var(name: &Free) -> Self {
        Self::var(Var::free(*name))
    }

    /// The declaration `name` at occurrence-specific levels, none where it is monomorphic — the shape elaboration writes for every reference to a declaration. The result is without a position; a call site holding the occurrence lifts its extent onto it.
    fn instance(name: Global, universes: impl Into<Universes>) -> Self {
        Self::from(Subterm::Instance(Instance {
            name,
            universes: universes.into(),
        }))
    }

    /// A bare silent hole, as a hole lowering wrote opens to where its attempt begins — a desugared omission, an omitted annotation, a match's goal or a lambda domain among them: empty spine (which resolves as the identity — see [`Metavar::spine`]) and [`MetavarOrigin::Hole`], so its solution is spliced silently at zonk.
    fn hole(id: impl Into<MetavarId>) -> Self {
        Self::metavar_birthed(id, MetavarOrigin::Hole, Vec::new())
    }

    /// A bare written goal `?`, as a goal lowering wrote opens to: the same empty spine as [`Self::hole`] under [`MetavarOrigin::Goal`], which makes zonk *report* what elaboration determined for it — scope, type, and solution — instead of splicing silently.
    fn goal(id: impl Into<MetavarId>) -> Self {
        Self::metavar_birthed(id, MetavarOrigin::Goal, Vec::new())
    }

    /// A metavariable carrying its provenance and birth spine: a hole or goal rebuilt at its birth point with the identity spine over its frozen telescope, or an elaborator insertion minted with its provenance (see [`Metavar::origin`] and [`Metavar::spine`]).
    fn metavar_birthed(
        id: impl Into<MetavarId>,
        origin: MetavarOrigin,
        spine: impl Into<MetavarSpine>,
    ) -> Self {
        Self::from(Subterm::Metavar(Metavar {
            id: id.into(),
            spine: spine.into(),
            origin,
        }))
    }

    fn func_type<I, N, T, O>(params: I, output: O) -> Self
    where
        I: IntoIterator<Item = (N, T)>,
        N: Labelled<Self::Place>,
        T: Into<Self>,
        O: Into<Self>,
    {
        Self::func_type_marked(
            params
                .into_iter()
                .map(|(binder, type_)| (Plicity::Explicit, binder, type_)),
            output,
        )
    }

    /// Build a Π-type from `(plicity, label, type)` binders, each entry of its telescope under its mark. The all-explicit shorthand is the crate-internal `func_type`.
    fn func_type_marked<I, N, T, O>(params: I, output: O) -> Self
    where
        I: IntoIterator<Item = (Plicity, N, T)>,
        N: Labelled<Self::Place>,
        T: Into<Self>,
        O: Into<Self>,
    {
        Self::from(Subterm::FuncType(FuncType {
            telescope: Telescope::build_marked(params, output.into()),
        }))
    }

    /// Build an all-explicit function literal from `(label, annotation)` parameters, closing the body over the labels via a [`Telescope`]. Every binder is stamped [`Plicity::Explicit`] — use [`Self::func_marked`] for a function containing hidden binders. There is deliberately no unmarked "trust me" constructor for a hidden-binder function.
    fn func<I, N, T, B>(params: I, body: B) -> Self
    where
        I: IntoIterator<Item = (N, T)>,
        N: Labelled<Self::Place>,
        T: Into<Self>,
        B: Into<Self>,
    {
        Self::func_marked(
            params
                .into_iter()
                .map(|(binder, type_)| (Plicity::Explicit, binder, type_)),
            body,
        )
    }

    /// Build a function literal from `(plicity, label, annotation)` binders, each entry of its telescope under its mark. The all-explicit shorthand is [`Self::func`].
    fn func_marked<I, N, T, B>(params: I, body: B) -> Self
    where
        I: IntoIterator<Item = (Plicity, N, T)>,
        N: Labelled<Self::Place>,
        T: Into<Self>,
        B: Into<Self>,
    {
        Self::from(Subterm::Func(Func {
            telescope: Telescope::build_marked(params, body.into()),
        }))
    }

    /// Build an application whose arguments are all explicit — the common case; [`Self::apply_marked`] when call-site plicity marks matter.
    fn apply<H, I, P>(head: H, params: I) -> Self
    where
        H: Into<Self>,
        I: IntoIterator<Item = P>,
        P: Into<Self>,
    {
        Self::apply_marked(
            head,
            params.into_iter().map(|p| (Plicity::Explicit, p.into())),
        )
    }

    /// Build an application with a per-argument plicity mark — the call-site `@`/`use` marks core must carry for the elaborator to decide which binder each argument fills (see [`Apply`]).
    fn apply_marked<H, I, P>(head: H, params: I) -> Self
    where
        H: Into<Self>,
        I: IntoIterator<Item = (Plicity, P)>,
        P: Into<Self>,
    {
        Self::from(Subterm::Apply(Apply {
            head: head.into(),
            arguments: params
                .into_iter()
                .map(|(plicity, param)| Argument {
                    term: param.into(),
                    plicity,
                })
                .collect(),
        }))
    }

    fn tuple_type_unit() -> Self {
        Self::from(Subterm::TupleType(TupleType {
            telescope: Telescope::done(()),
        }))
    }

    /// Build a dependent tuple (Σ) type from `(label, type)` fields: each field's type is closed over the labels before it — written order mirrors telescope order.
    fn tuple_type<I, N, T>(fields: I) -> Self
    where
        I: IntoIterator<Item = (N, T)>,
        N: Labelled<Self::Place>,
        T: Into<Self>,
    {
        let telescope = Telescope::build(fields, ());

        Self::from(Subterm::TupleType(TupleType { telescope }))
    }

    /// A positional tuple literal.
    fn tuple<I, T>(fields: I) -> Self
    where
        I: IntoIterator<Item = T>,
        T: Into<Self>,
    {
        Self::from(Subterm::Tuple(Tuple {
            fields: fields.into_iter().map(|t| t.into()).collect(),
        }))
    }

    /// A projection of a tuple's slot `index` — the normal form an elaborated projection out of a tuple takes, and the form the compiler's own are built in (cf. [`Field`]). One out of a structure's value is [`Self::proj_struct`].
    fn proj<H: Into<Self>>(head: H, index: usize) -> Self {
        Self::from(Subterm::Proj(Proj {
            head: head.into(),
            field: Field::Tuple(index),
        }))
    }

    /// A projection of the slot `index` of `structure`'s fields, out of a value of it — the normal form an elaborated projection out of a structure takes.
    fn proj_struct<H: Into<Self>>(head: H, structure: Global, index: usize) -> Self {
        Self::from(Subterm::Proj(Proj {
            head: head.into(),
            field: Field::Struct(structure, index),
        }))
    }

    /// Build an [`InductType`] normal form — the body of the generated type-constructor function. See the type's docs for the `params`/`indices` split.
    fn induct_type<I, P, J, Q>(name: Global, params: I, indices: J) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
        J: IntoIterator<Item = Q>,
        Q: Into<Self>,
    {
        Self::induct_type_at(name, Vec::<Level>::new(), params, indices)
    }

    fn induct_type_at<I, P, J, Q>(
        name: Global,
        universes: impl Into<Universes>,
        params: I,
        indices: J,
    ) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
        J: IntoIterator<Item = Q>,
        Q: Into<Self>,
    {
        Self::from(Subterm::InductType(InductType {
            name,
            universes: universes.into(),
            params: params.into_iter().map(|p| p.into()).collect(),
            indices: indices.into_iter().map(|i| i.into()).collect(),
        }))
    }

    /// Build a [`Variant`] normal form — the body of a generated value-constructor function. `name`/`params` are stored redundantly on purpose; see the type's docs.
    fn variant<I, P, A, J, Q>(name: Global, params: I, tag: A, payload: J) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
        A: Into<Atom>,
        J: IntoIterator<Item = Q>,
        Q: Into<Self>,
    {
        Self::variant_at(name, Vec::<Level>::new(), params, tag, payload)
    }

    fn variant_at<I, P, A, J, Q>(
        name: Global,
        universes: impl Into<Universes>,
        params: I,
        tag: A,
        payload: J,
    ) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
        A: Into<Atom>,
        J: IntoIterator<Item = Q>,
        Q: Into<Self>,
    {
        Self::from(Subterm::Variant(Variant {
            name,
            universes: universes.into(),
            params: params.into_iter().map(|p| p.into()).collect(),
            tag: tag.into(),
            payload: payload.into_iter().map(|p| p.into()).collect(),
        }))
    }

    /// Build a [`StructType`] normal form — what the generated type-former's body reduces to. Users never write one directly; see the type's docs.
    fn struct_type<I, P>(name: Global, params: I) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
    {
        Self::struct_type_at(name, Vec::<Level>::new(), params)
    }

    fn struct_type_at<I, P>(name: Global, universes: impl Into<Universes>, params: I) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
    {
        Self::from(Subterm::StructType(StructType {
            name,
            universes: universes.into(),
            params: params.into_iter().map(|p| p.into()).collect(),
        }))
    }

    /// A struct value with no written field names — the positional normal form (post-elaboration and every internal build), mirroring `tuple`.
    fn struct_<I, P, J, Q>(name: Global, params: I, fields: J) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
        J: IntoIterator<Item = Q>,
        Q: Into<Self>,
    {
        Self::struct_at(name, Vec::<Level>::new(), params, fields)
    }

    fn struct_at<I, P, J, Q>(
        name: Global,
        universes: impl Into<Universes>,
        params: I,
        fields: J,
    ) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Self>,
        J: IntoIterator<Item = Q>,
        Q: Into<Self>,
    {
        Self::from(Subterm::Struct(Struct {
            name,
            universes: universes.into(),
            params: params.into_iter().map(|p| p.into()).collect(),
            fields: fields.into_iter().map(|f| f.into()).collect(),
        }))
    }

    /// Build the intrinsic eliminator of `family`, a nominal inductive ([`Cases::Induct`]), at `goal`: one arm per constructor tag, each closed over its payload binders (all-explicit). `Term::induct_match_marked` carries per-binder plicity.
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
            cases
                .into_iter()
                .map(|(atom, binders, body)| (atom, explicit_arm(binders), body)),
            None,
        )
    }

    /// [`Self::induct_match`] carrying the written constructor-pattern plicity of each payload binder, with the optional `| _ =>` catch-all folded in.
    fn induct_match_marked<H, G, I, A, B>(
        family: Global,
        head: H,
        goal: G,
        cases: I,
        default: Option<Self>,
    ) -> Self
    where
        H: Into<Self>,
        G: Into<Self>,
        I: IntoIterator<Item = (A, Vec<(Plicity, Free)>, B)>,
        A: Into<Atom>,
        B: Into<Self>,
    {
        match_at(
            head.into(),
            goal.into(),
            Cases::Induct {
                family,
                cases: induct_cases_marked(cases),
                default,
                stated: None,
            },
        )
    }

    /// Build the `Bool` eliminator ([`Cases::Bool`]) at `goal`: a false arm and a true arm, neither binding anything.
    fn bool_match<H, G, F, T>(head: H, goal: G, false_case: F, true_case: T) -> Self
    where
        H: Into<Self>,
        G: Into<Self>,
        F: Into<Self>,
        T: Into<Self>,
    {
        match_at(
            head.into(),
            goal.into(),
            Cases::Bool {
                false_case: false_case.into(),
                true_case: true_case.into(),
            },
        )
    }

    /// Build the `Nat` case split ([`Carrier::Nat`]) at `goal`: a zero arm plus a successor arm closed over its predecessor — `Nat`'s generator carries no payload, so the cons arm binds one fewer variable than `Bytes`/`List`'s.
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
        match_at(
            head.into(),
            goal.into(),
            Cases::FreeMonoid {
                carrier: Carrier::Nat {
                    empty_case: zero_case.into(),
                    cons_case: Scope::close(One, &[pred_binder], succ_case.into()),
                },
            },
        )
    }

    /// Build a [`Cases::Switch`] match at `goal`: sparse dispatch on specific literal `Nat` values, one at least and each once, with a mandatory default arm. The arms bind nothing — unlike [`Self::nat_match`], whose successor arm binds its predecessor.
    fn switch<H, G, I, K, B, D>(head: H, goal: G, cases: I, default: D) -> Self
    where
        H: Into<Self>,
        G: Into<Self>,
        K: Into<Natural>,
        I: IntoIterator<Item = (K, B)>,
        B: Into<Self>,
        D: Into<Self>,
    {
        match_at(
            head.into(),
            goal.into(),
            Cases::Switch {
                // Through a `BTreeMap` so the arms come out strictly ascending whatever order the caller enumerated them in — the canonical form [`Keyed`] states.
                keys: Keys::Nat(
                    Keyed::new(
                        cases
                            .into_iter()
                            .map(|(n, b)| (n.into(), b.into()))
                            .collect::<BTreeMap<_, _>>()
                            .into_iter()
                            .collect(),
                    )
                    .expect("a switch writes a key"),
                ),
                default: default.into(),
            },
        )
    }

    /// Prepend a single non-recursive binding `binder = body : type_` in front of `tail`. `body` is deliberately *not* closed over `binder` — a `let` is non-recursive; use [`Self::rec`] for self-reference.
    ///
    /// When `tail` is itself a [`Let`] block, the binding is *merged* into it so a run of `let`s becomes one flat block, not a nest: `binder` becomes the block's new outermost binding, every existing binding and the tail step over one more binder (`capture`/reclose shift them by one), and free occurrences of `binder` in them bind to it. Building a block bottom-up — as `into_core` and the elaborator's rebuild both do — therefore yields a single `Let`, and the flatness is what bounds every later walk over it. A `tail` that is not a `Let` (a `!`-bind's `Apply`, a `rec`, a base term) starts a fresh one-binding block, so effect boundaries segment naturally.
    fn let_<N, T, B, U>(binder: &N, type_: T, body: B, tail: U) -> Self
    where
        N: Labelled<Self::Place>,
        T: Into<Self>,
        B: Into<Self>,
        U: Into<Self>,
    {
        let type_ = type_.into();
        let body = body.into();
        let tail = tail.into();
        let local = binder.local();

        match tail.shape() {
            Some(Subterm::Let(block)) => {
                let (bindings, tail) = block.clone().into_parts();
                let mut merged = Vec::with_capacity(bindings.len() + 1);
                merged.push(LetBinding::new(type_, body));

                for binding in bindings {
                    let (binding_type, binding_value) = binding.into_parts();
                    merged.push(LetBinding::new(
                        binding_type.capture(&[&local]),
                        binding_value.capture(&[&local]),
                    ));
                }

                Self::from(Subterm::Let(Let::new(merged, tail.prepend(&[binder]))))
            }
            // The tail is a term of its own, written where it was: closed as the node it is, it keeps its extent, so a refusal at its root is placed at it and not at the block.
            _ => Self::from(Subterm::Let(Let::new(
                vec![LetBinding::new(type_, body)],
                Scope::close(Many(1), &[binder], tail),
            ))),
        }
    }

    /// Build one flat [`Let`] block from `(binder, type, value)` items in binding order: each binding closed over the binders before it, the tail over all of them, and a `Let` tail merged in after them. The block [`Self::let_`] reaches merging the items one at a time from the last — reached in one walk per term.
    ///
    /// Merging a binding re-closes every binding after it, so building `k` of them one at a time walks the block `k` times over: quadratic in bindings whose terms are small, and cubic in the elaborator's rebuild, where each binding's type carries metavariable spines as long as the binders before it.
    fn let_block<N: Labelled<Self::Place>>(items: Vec<(N, Self, Self)>, tail: Self) -> Self {
        if items.is_empty() {
            return tail;
        }

        let binders = items
            .iter()
            .map(|(binder, _, _)| binder)
            .collect::<Vec<_>>();

        // A binding's index `p` names the `p`-th binder of the block, outermost first, which is the order `capture` numbers a list in. Each binding is closed over a prefix of one list, so a name's place in it is looked up once for all of them: searched per prefix and occurrence, a block would cost its length times its occurrences.
        let mut places = HashMap::new();
        for (place, binder) in binders.iter().enumerate() {
            places.entry(binder.local()).or_insert(place);
        }
        let closed = |term: &Self, count: usize, oldest: u64| {
            Self::captured(term, count, oldest, |name| {
                places.get(name).copied().filter(|&place| place < count)
            })
        };
        let mut oldest = u64::MAX;
        let mut bindings = Vec::with_capacity(items.len());
        for (index, (binder, type_, value)) in items.iter().enumerate() {
            bindings.push(match index {
                0 => LetBinding::new(type_.clone(), value.clone()),
                _ => LetBinding::new(closed(type_, index, oldest), closed(value, index, oldest)),
            });
            oldest = oldest.min(binder.local().index());
        }

        // The tail keeps where it was written, as in [`Self::let_`].
        let tail = match tail.shape() {
            Some(Subterm::Let(block)) => {
                let (inner, tail) = block.clone().into_parts();
                for binding in inner {
                    let (binding_type, binding_value) = binding.into_parts();
                    bindings.push(LetBinding::new(
                        closed(&binding_type, binders.len(), oldest),
                        closed(&binding_value, binders.len(), oldest),
                    ));
                }

                tail.prepend(&binders)
            }
            _ => Scope::close(Many(binders.len()), &binders, tail),
        };

        Self::from(Subterm::Let(Let::new(bindings, tail)))
    }

    /// Build a [`Rec`] block from `(label, type, value)` items: every type, every value, and the tail are closed over the full label list, so the items may reference one another (and themselves) by name.
    fn rec<I, N, T, U, V>(items: I, tail: V) -> Self
    where
        I: IntoIterator<Item = (N, T, U)>,
        N: Labelled<Self::Place> + Clone,
        T: Into<Self>,
        U: Into<Self>,
        V: Into<Self>,
    {
        let items = items
            .into_iter()
            .map(|(name, type_, value)| (name, type_.into(), value.into()))
            .collect::<Vec<_>>();

        let members = items.iter().map(|(name, _, _)| name).collect::<Vec<_>>();
        let arity = Many(members.len());
        let group = RecGroup::closing(items.clone());

        Self::from(Subterm::Rec(Rec::new(
            group,
            Scope::close(arity, &members, tail.into()),
        )))
    }

    /// Member `index` of `group`, spelled as what it is: the group bound, with a tail that selects one member. `rec f and g; f`.
    ///
    /// This is an ordinary [`Rec`] node and not a form of its own, which is what keeps one typing rule from having to be written twice — a member occurrence is checked by the rule that checks the group, because it *is* the group. Opening this tail over the group's members yields the same term back, so a projection is the fixed point of `rec` unfolding and therefore a normal form; `Term::as_rec_proj` is how a reducer recognizes one without running the substitution to find out.
    fn rec_proj(group: RecGroup<Self>, index: usize) -> Self {
        assert!(
            index < group.length(),
            "recursive member index out of bounds"
        );

        let tail = Scope::constant(Many(group.length()), Self::var(Var::bound(index)));

        Self::from(Subterm::Rec(Rec::new(group, tail)))
    }
}

impl<T: Shaped + From<Subterm<T>>> Build for T {}

/// Build a match node at `goal`.
fn match_at<T: Build>(head: T, goal: T, cases: Cases<T>) -> T {
    T::from(Subterm::Match(Match { head, goal, cases }))
}

/// Build the arm map from `(tag, [(plicity, binder)], body)` triples, keeping one plicity mark per payload binder (the [`InductArm`] invariant).
fn induct_cases_marked<T: Shaped, I, A, B>(cases: I) -> Vec<(Atom, InductArm<T>)>
where
    I: IntoIterator<Item = (A, Vec<(Plicity, Free)>, B)>,
    A: Into<Atom>,
    B: Into<T>,
{
    cases
        .into_iter()
        .map(|(atom, binders, body)| {
            let (plicities, names): (Vec<Plicity>, Vec<Free>) = binders.into_iter().unzip();
            let payload = names.iter().collect::<Vec<_>>();
            (
                atom.into(),
                InductArm::new(
                    Scope::close(Many(payload.len()), &payload, body.into()),
                    plicities,
                ),
            )
        })
        .collect()
}

/// Stamp one arm's payload binders with [`Plicity::Explicit`], the shape the plicity-marked inductive-match builders consume — the all-explicit builders' per-arm adapter.
fn explicit_arm<L>(binders: Vec<L>) -> Vec<(Plicity, L)> {
    binders
        .into_iter()
        .map(|label| (Plicity::Explicit, label))
        .collect()
}
