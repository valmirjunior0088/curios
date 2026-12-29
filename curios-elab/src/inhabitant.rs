//! The inhabitant of a member of a recursion not shown to end: a value of what the member answers, found here and written beside it, which the certifier types ([A recursion not shown to end answers a type that has a value](../../documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).
//!
//! **A search, and nothing rests on it.** What it finds is elaborated whole at the member's type, as written code is, and typed again by the certifier; one that falls short refuses a program and admits none.
//!
//! **It runs before the declaration's levels close, while the members are locals**, so a value that fits only where one level is no higher than another states that of the declaration, as an arm of the member answering it does. What the type's formers build is tried before what the scope gives, so a level is tied to a parameter's only where nothing else is a value.

use {
    crate::{
        Context, Entailed, Error, Expectation, Mode, Outcome, Sought, Spines, Trivial,
        convert_outcome, elaborate, entail, hold_spines, is_prop, reduce_with, subsume_outcome,
        trivially_inhabited, zonk_solved_term_metas,
    },
    curios_analysis::stopped_at,
    curios_common::{Plicity, recurse},
    curios_core::{
        Advance, Apply, Atom, Bound, Build, Carrier, Cases, Cost, Cursor, Entry, Exhaustion, Free,
        Func, FuncType, Global, InductType, Intrinsic, Match, Nat, Quality, ReduceError,
        StructType, Subterm, Telescope, Term, TupleType,
    },
    curios_num::{Binary, Floating},
    curios_surface::embed,
    std::{
        collections::{BTreeSet, HashMap},
        mem,
    },
};

/// How often one search chooses an entry again. A proof that rests on several entries is asked at every choice of them together, `n^k` for `k` entries of `n` values each, so a type that has no value would otherwise spend the declaration's budget before it was refused.
const CHOSEN_AGAIN: usize = 1024;

/// The inhabitant of a member at `type_` of body `body`: a function literal over the carriers of effects its value rests on, elaborated, holding no hole. `None` where none is found. It names none of `barred`, the member's own local and those of the members after it, which have no value yet.
pub fn inhabitant(
    context: &mut Context,
    barred: &[Free],
    type_: &Term,
    body: &Term,
) -> Result<Option<Term>, Error> {
    let mut search = Search {
        barred,
        opened: Vec::new(),
        carriers: Vec::new(),
        entered: Vec::new(),
        applying: Vec::new(),
        made: HashMap::new(),
        barren: HashMap::new(),
        kept_out: BTreeSet::new(),
        chosen_again: 0,
        unmet: Vec::new(),
    };
    // The carriers the search assumes are the literal's own to bind, so none is in scope past it.
    context.with_frame(|context| {
        let Some(value) = search.member(context, type_, body)? else {
            return Ok(None);
        };

        literal(context, &search.carriers, &value, type_)
    })
}

/// The function literal of `value`, a term at `type_`, over each of `carriers` it rests on, one the type of another names among them, elaborated: `None` where `value` is none of `type_`. `carriers` stands in the order each was met, so a type names those before it alone.
fn literal(
    context: &mut Context,
    carriers: &[(Plicity, Free, Term)],
    value: &Term,
    type_: &Term,
) -> Result<Option<Term>, Error> {
    let mut bound = Vec::<(Plicity, Free, Term)>::new();
    for carrier in carriers.iter().rev() {
        let (_, name, _) = carrier;
        if value.mentions_free(name) || bound.iter().any(|(_, _, type_)| type_.mentions_free(name))
        {
            bound.push(carrier.clone());
        }
    }
    bound.reverse();

    fitted(
        context,
        &Term::func_marked(bound.clone(), value.clone()),
        &Term::func_type_marked(bound, type_.clone()),
    )
}

/// `candidate` elaborated at `type_` as written code is, what that solves kept; `None`, and all of it undone, where it is refused or a hole of it stands open.
fn fitted(context: &mut Context, candidate: &Term, type_: &Term) -> Result<Option<Term>, Error> {
    let candidate = embed(&zonk_solved_term_metas(context, candidate));

    kept_where_found(context, |context| {
        let elaborated = context.with_oracle(|context| {
            elaborate(
                context,
                &candidate,
                Mode::Check(Expectation::own(type_.clone())),
            )
        });
        match elaborated {
            Ok((value, _)) => {
                let value = zonk_solved_term_metas(context, &value);
                Ok((!value.has_metavar()).then_some(value))
            }
            Err(refusal) if refusal.is_exhausted() => Err(refusal),
            Err(_) => Ok(None),
        }
    })
}

/// What `find` finds, with what finding it solved: all of that undone where it finds nothing or is refused.
fn kept_where_found<T>(
    context: &mut Context,
    find: impl FnOnce(&mut Context) -> Result<Option<T>, Error>,
) -> Result<Option<T>, Error> {
    let mark = context.solution_mark();
    let found = find(context);
    if !matches!(found, Ok(Some(_))) {
        context.rollback_solutions(mark);
    }
    context.end_solutions(mark);

    found
}

struct Search<'b> {
    /// The members no value names.
    barred: &'b [Free],
    /// The parameters of the functions being built, outermost first, each at its type: what the scope gives.
    opened: Vec<(Plicity, Free, Term)>,
    /// Each carrier of an effect a value rests on, as the local standing for it at its type.
    carriers: Vec<(Plicity, Free, Term)>,
    /// The families and structures being built, each by its name and the instance asked, entered where none of them keeps it out ([`kept_out_by`]).
    entered: Vec<(Global, Term)>,
    /// The parameters being applied, each set aside while its arguments are built.
    applying: Vec<Free>,
    /// The value made of each type asked so far, those that name a parameter since left dropped as it is.
    made: HashMap<Term, Term>,
    /// Each type asked so far of which none is made, by the places in `entered` that rests on ([`Search::kept_out`]): dropped as one of them is left, and set aside while the scope is another.
    barren: HashMap<Term, BTreeSet<usize>>,
    /// The places in `entered` of those that kept a former from being entered, in what is being made.
    kept_out: BTreeSet<usize>,
    /// How often an entry was chosen again, [`CHOSEN_AGAIN`] at most.
    chosen_again: usize,
    /// What the arms being read bind and no value stands for, each a name an answer may not hold.
    unmet: Vec<Free>,
}

/// What filling the entries of a telescope came to.
enum Filled {
    Whole,
    /// An entry was given no value, every one tried for it leaving an entry after it without: the places of the entries whose choice what failed rests on, the one named by its type among them.
    Short(BTreeSet<usize>),
}

/// A step from a parameter to a part of what it holds.
enum Step {
    Component(usize),
    Field(Global, usize),
    /// Applied over the function type's telescope to an argument each: a hole, which the comparison with the type asked may have solved, or a value built already.
    Applied(Telescope<Term>, Vec<Term>),
}

impl Search<'_> {
    /// Whether `term` names what no value may: a member, or what an arm binds.
    fn is_barred(&self, term: &Term) -> bool {
        self.barred
            .iter()
            .chain(&self.unmet)
            .any(|name| term.mentions_free(name))
    }

    /// A value of what a member at `type_` of body `body` answers under its parameters: one of the type, and failing that one its text shows ([`Search::answered`]).
    fn member(
        &mut self,
        context: &mut Context,
        type_: &Term,
        body: &Term,
    ) -> Result<Option<Term>, Error> {
        let reduced = reduce_with(context, type_)?;
        if let Subterm::FuncType(FuncType { telescope }) = &*reduced
            && let Subterm::Func(Func { telescope: lambda }) = &**body
            && lambda.len() == telescope.len()
        {
            return self.function(context, telescope, |search, context, binders, answer| {
                search.member(context, answer, &lambda.open(binders))
            });
        }
        if let Some(value) = self.value(context, type_)? {
            return Ok(Some(value));
        }

        self.answered(context, type_, body)
    }

    /// The first of what the arms of `body` answer that is a value of `type_`, read past a block's bindings and a lambda applied on the spot to what each stands for.
    ///
    /// **An arm's answer is a value only where it is one of the parameters alone.** What the arm's guard establishes holds in the arm, so an answer typed under it and not without it is none.
    fn answered(
        &mut self,
        context: &mut Context,
        type_: &Term,
        body: &Term,
    ) -> Result<Option<Term>, Error> {
        recurse(|| match &**body {
            Subterm::Match(Match { head, cases, .. }) => {
                let around = self.unmet.len();
                let mut found = Ok(None);
                for arm in self.arms(context, head, cases)? {
                    found = self.answered(context, type_, &arm);
                    if !matches!(found, Ok(None)) {
                        break;
                    }
                }
                self.unmet.truncate(around);

                found
            }
            Subterm::Let(block) => {
                let mut values = Vec::<Term>::new();
                for binding in block.bindings() {
                    let value = binding
                        .value()
                        .instantiate(&values.iter().collect::<Vec<_>>());
                    values.push(value);
                }

                self.answered(
                    context,
                    type_,
                    &block.tail().open(&values.iter().collect::<Vec<_>>()),
                )
            }
            Subterm::Apply(Apply { head, arguments })
                if let Subterm::Func(Func { telescope }) = &**head
                    && telescope.len() == arguments.len() =>
            {
                let arguments = arguments
                    .iter()
                    .map(|argument| &argument.term)
                    .collect::<Vec<_>>();

                self.answered(context, type_, &telescope.open(&arguments))
            }
            _ => {
                let answer = zonk_solved_term_metas(context, body);
                match self.is_barred(&answer) {
                    true => Ok(None),
                    false => {
                        let literal = literal(context, &self.carriers, &answer, type_)?;
                        Ok(literal.map(|_| answer))
                    }
                }
            }
        })
    }

    /// Each arm of `cases`, a match on `head`, opened at what stands for each of its binders ([`Search::standing`]).
    fn arms(
        &mut self,
        context: &mut Context,
        head: &Term,
        cases: &Cases,
    ) -> Result<Vec<Term>, Error> {
        Ok(match cases {
            Cases::Bool {
                false_case,
                true_case,
            } => vec![false_case.clone(), true_case.clone()],
            Cases::Switch { keys, default } => keys.bodies().chain([default]).cloned().collect(),
            Cases::Induct { cases, default, .. } => {
                let family = taken_apart(context, head)?;
                let mut arms = Vec::new();
                for (tag, arm) in cases {
                    let payload = family
                        .as_ref()
                        .map(|family| payload_of(context, family, tag))
                        .transpose()?;
                    let mut cursor = payload.as_ref().map(Telescope::cursor);
                    let mut binders = Vec::new();
                    for _ in 0..arm.arity() {
                        let domain = cursor
                            .as_ref()
                            .and_then(Cursor::entry)
                            .map(|entry| entry.domain);
                        let binder = self.standing(context, domain.as_ref())?;
                        if let Some(cursor) = &mut cursor {
                            cursor.advance(binder.clone());
                        }
                        binders.push(binder);
                    }
                    arms.push(arm.open(&binders.iter().collect::<Vec<_>>()));
                }

                arms.into_iter().chain(default.clone()).collect()
            }
            Cases::FreeMonoid { carrier } => {
                let binders = carrier
                    .cons_domains()
                    .iter()
                    .map(|domain| self.standing(context, Some(domain)))
                    .collect::<Result<Vec<_>, _>>()?;
                match carrier {
                    Carrier::Nat {
                        empty_case,
                        cons_case,
                    } => vec![empty_case.clone(), cons_case.open(&[&binders[0]])],
                    Carrier::Bytes {
                        empty_case,
                        cons_case,
                    }
                    | Carrier::List {
                        empty_case,
                        cons_case,
                        ..
                    } => vec![
                        empty_case.clone(),
                        cons_case.open(&[&binders[0], &binders[1]]),
                    ],
                }
            }
        })
    }

    /// What stands for an arm's binder at `domain`, so that what the arm answers names nothing the arm binds: a value of its type, and a name no answer may hold where it has none or its type is not known.
    fn standing(&mut self, context: &mut Context, domain: Option<&Term>) -> Result<Term, Error> {
        if let Some(domain) = domain
            && !self.is_barred(domain)
            && let Some(value) = self.value(context, domain)?
        {
            return Ok(value);
        }
        let name = context.fresh(None);
        self.unmet.push(name);

        Ok(Term::free_var(&name))
    }

    /// A value of `type_`: for a proposition the prover's, then one its formers build, then one the scope gives.
    fn value(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        recurse(|| {
            if let Some(made) = self.made(context, type_)? {
                return Ok(Some(made));
            }

            self.given(context, type_, 0)
        })
    }

    /// A value of `type_` the scope is not asked for: for a proposition the prover's, and otherwise one its formers build.
    ///
    /// **One is made once for each type.** A structure that holds another twice would otherwise build it twice at each level, and one of sixty levels more often than any budget allows; the value is one term, held at both places, so what is built grows with the types and not with the paths through them. A type of which none is made is asked once as well, for as long as what kept a former out stands and the scope is the same.
    fn made(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        if let Some(made) = self.made.get(type_) {
            return Ok(Some(made.clone()));
        }
        if let Some(rests_on) = self.barren.get(type_) {
            self.kept_out.extend(rests_on);
            return Ok(None);
        }
        step(context, type_)?;
        let around = mem::take(&mut self.kept_out);
        let reduced = reduce_with(context, type_)?;
        let proof = match is_prop(context, &reduced)? {
            true => self.proof(context, type_)?,
            false => None,
        };
        let made = match proof {
            Some(proof) => Some(proof),
            None => self.built(context, &reduced)?,
        };
        // One entered in making it is entered again wherever it is asked, and keeps the same out.
        let mut rests_on = mem::replace(&mut self.kept_out, around);
        rests_on.retain(|place| *place < self.entered.len());
        self.kept_out.extend(&rests_on);
        if !type_.has_metavar() {
            match &made {
                Some(made) => {
                    let made = zonk_solved_term_metas(context, made);
                    if !made.has_metavar() {
                        self.made.insert(type_.clone(), made);
                    }
                }
                None => {
                    self.barren.insert(type_.clone(), rests_on);
                }
            }
        }

        Ok(made)
    }

    /// The proof an omitted one of `type_` would be filled with.
    fn proof(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        kept_where_found(context, |context| {
            let proof = match trivially_inhabited(context, type_)? {
                Trivial::Proof(proof) => proof,
                Trivial::Reduct(reduced) => match entail(context, type_, &reduced)? {
                    Entailed::Proved(proof) => proof,
                    Entailed::Refused(_) => return Ok(None),
                },
            };
            let proof = zonk_solved_term_metas(context, &proof);

            Ok((!self.is_barred(&proof)).then_some(proof))
        })
    }

    /// A value of `type_`, reduced, built from its formers.
    fn built(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        match &**type_ {
            Subterm::Intrinsic(carrier) => {
                let literal = match carrier {
                    Intrinsic::BoolType => Intrinsic::Bool(false),
                    Intrinsic::NatType => Intrinsic::Nat(Nat::new(0usize)),
                    Intrinsic::ByteType => Intrinsic::Byte(0),
                    Intrinsic::IntType => Intrinsic::Int(0.into()),
                    Intrinsic::FltType => Intrinsic::Flt(Floating::zero(false)),
                    Intrinsic::BytesType => Intrinsic::Bytes(Binary::empty()),
                    Intrinsic::ListType(element) => Intrinsic::List {
                        element: element.clone(),
                        items: Vec::new().into(),
                    },
                    Intrinsic::IoType(_)
                    | Intrinsic::BoxType(_)
                    | Intrinsic::LatchType
                    | Intrinsic::HandleType => return Ok(Some(self.carrier(context, type_))),
                    // An operation standing unreduced, a type among them, is no former.
                    _ => return Ok(None),
                };

                Ok(Some(Term::intrinsic(literal)))
            }
            // `{}` is data, so a value of `Type` alone: one at a sort the declaration leaves to its caller has none at `Prop`.
            Subterm::Sort(sort) if matches!(sort.quality, Quality::Type) => {
                Ok(Some(Term::tuple_type_unit()))
            }
            Subterm::FuncType(FuncType { telescope }) => {
                self.function(context, telescope, |search, context, _, answer| {
                    search.value(context, answer)
                })
            }
            Subterm::TupleType(TupleType { telescope }) => {
                Ok(self.entries(context, telescope, None)?.map(Term::tuple))
            }
            Subterm::InductType(family) => self.entering(family.name, type_, |search| {
                search.constructed(context, family)
            }),
            Subterm::StructType(record) => {
                let fields = fields_of(context, record)?;
                let built = self.entering(record.name, type_, |search| {
                    search.entries(context, &fields, None)
                })?;

                Ok(built.map(|fields| {
                    Term::struct_at(
                        record.name,
                        record.universes.clone(),
                        record.params.clone(),
                        fields,
                    )
                }))
            }
            _ => Ok(None),
        }
    }

    /// A lambda over `telescope`, its parameters given while `build` builds what it answers, handed those and the type.
    fn function(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<Term>,
        build: impl FnOnce(&mut Self, &mut Context, &[&Term], &Term) -> Result<Option<Term>, Error>,
    ) -> Result<Option<Term>, Error> {
        let around = self.opened.len();
        let barren = mem::take(&mut self.barren);
        let carriers = self.carriers.len();
        let answered = context.with_frame(|context| {
            let mut cursor = telescope.cursor();
            while let Some(Entry { mark, domain, .. }) = cursor.entry() {
                let binder = context.advance_assumed(&mut cursor, &domain);
                self.opened.push((mark, binder, domain));
            }
            let answer = cursor.body().expect("a cursor past every entry");

            let binders = self.opened[around..]
                .iter()
                .map(|(_, binder, _)| Term::free_var(binder))
                .collect::<Vec<_>>();
            let value = build(self, context, &binders.iter().collect::<Vec<_>>(), &answer)?;

            Ok::<_, Error>(value.map(|value| zonk_solved_term_metas(context, &value)))
        });
        self.barren = barren;
        // A carrier is closed over the parameters it was met under, so it stands past them.
        for (_, name, type_) in &self.carriers[carriers..] {
            context.assume(name, type_);
        }
        let parameters = self.opened.split_off(around);
        self.made.retain(|_, made| {
            !parameters
                .iter()
                .any(|(_, binder, _)| made.mentions_free(binder))
        });

        Ok(answered?.map(|value| Term::func_marked(parameters, value)))
    }

    /// The local standing for `carrier`, an effect's, at the parameters opened around it: the one value taken without a term, as the certifier takes it. It is in scope from here on, so a type that names it is one an index may be found at.
    fn carrier(&mut self, context: &mut Context, carrier: &Term) -> Term {
        let name = context.fresh(None);
        let local = Term::free_var(&name);
        let (type_, value) = match self.opened.is_empty() {
            true => (carrier.clone(), local),
            false => (
                Term::func_type_marked(self.opened.clone(), carrier.clone()),
                Term::apply_marked(
                    local,
                    self.opened
                        .iter()
                        .map(|(mark, binder, _)| (*mark, Term::free_var(binder))),
                ),
            ),
        };
        context.assume(&name, &type_);
        self.carriers.push((Plicity::Explicit, name, type_));

        value
    }

    /// Build within `former` at `instance`, where it may be entered.
    fn entering<T>(
        &mut self,
        former: Global,
        instance: &Term,
        within: impl FnOnce(&mut Self) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        if let Some(place) = kept_out_by(&self.entered, former, instance) {
            self.kept_out.insert(place);
            return Ok(None);
        }
        let place = self.entered.len();
        self.entered.push((former, instance.clone()));
        let built = within(self);
        self.entered.pop();
        self.barren.retain(|_, rests_on| !rests_on.contains(&place));

        built
    }

    /// The first constructor of `family`, at the instance asked, that targets it and whose payload is built.
    fn constructed(
        &mut self,
        context: &mut Context,
        family: &InductType,
    ) -> Result<Option<Term>, Error> {
        let tags = context
            .induct_decl(&family.name)
            .expect("a family a type names is declared")
            .constructor_order()
            .cloned()
            .collect::<Vec<_>>();
        // Each index is computed before what it is made of is read off it: an argument it ignores is any value, and not the one a call in the type asked happens to hold.
        let indices = family
            .indices
            .iter()
            .map(|index| reduce_with(context, index))
            .collect::<Result<Vec<_>, _>>()?;
        let asked = Term::induct_type_at(
            family.name,
            family.universes.clone(),
            family.params.clone(),
            indices,
        );
        for tag in tags {
            let payload = payload_of(context, family, &tag)?;
            let (holes, targets) = holes(context, &payload);
            let targets = targets
                .iter()
                .map(|target| reduce_with(context, target))
                .collect::<Result<Vec<_>, _>>()?;
            let target = Term::induct_type_at(
                family.name,
                family.universes.clone(),
                family.params.clone(),
                targets,
            );
            let built = self.fitting(
                context,
                |context| compared(context, &Term::type_ground(), &target, &asked),
                |search, context| search.entries(context, &payload, Some(&holes)),
            )?;
            if let Some(payload) = built {
                return Ok(Some(Term::variant_at(
                    family.name,
                    family.universes.clone(),
                    family.params.clone(),
                    tag,
                    payload,
                )));
            }
        }

        Ok(None)
    }

    /// What `build` builds where `compare` holds, which solves what of it the comparison settles. One that waits on a part not built yet, an index that applies one, is asked again at what was built, and what does not hold then is no value.
    ///
    /// **What a comparison waits over is guessed, as a completing term guesses.** `?a + ?b` against `x + y` holds at more values than one, so the comparison answers none; an argument written `_` is read off the pair of operands it stands in, and so is one here ([`hold_spines`]).
    fn fitting<T>(
        &mut self,
        context: &mut Context,
        compare: impl Fn(&mut Context) -> Result<Outcome, Error>,
        build: impl FnOnce(&mut Self, &mut Context) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        kept_where_found(context, |context| {
            let before = compare(context)?;
            match &before {
                Outcome::Converts => {}
                Outcome::Blocked(waiting) => {
                    for problem in waiting {
                        hold_spines(context, problem, Sought::Solution, Spines::Held).map_err(
                            |error| spent_comparing(error, &problem.this, &problem.that),
                        )?;
                    }
                }
                Outcome::Mismatch(_) => return Ok(None),
            }
            let Some(built) = build(self, context)? else {
                return Ok(None);
            };
            let holds = matches!(before, Outcome::Converts)
                || matches!(compare(context)?, Outcome::Converts);

            Ok(holds.then_some(built))
        })
    }

    /// A value of each entry of `telescope`, each type read at the values before it. `holes` holds an unknown for each where a comparison was made over them: one it solved is that entry's value, and one it left open is solved to the value found.
    fn entries<B: Bound>(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<B>,
        holes: Option<&[Term]>,
    ) -> Result<Option<Vec<Term>>, Error> {
        let mut names = Vec::new();
        let mut named = Vec::new();
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            named.push(
                (0..names.len())
                    .filter(|earlier| domain.mentions_free(&names[*earlier]))
                    .collect::<BTreeSet<_>>(),
            );
            names.push(cursor.advance_fresh(|hint| context.fresh(hint)));
        }
        let mut values = Vec::new();
        let filled = self.fill(context, telescope, holes, &named, &mut values)?;

        Ok(matches!(filled, Filled::Whole).then_some(values))
    }

    /// [`Search::entries`] from the entry past `values` on, `named` the places of the entries each entry's type names.
    ///
    /// **An entry is chosen again only for one that rests on it.** Where a later entry has no value, what it was asked rests on the entries its type names, and on what those rest on in turn: the nearest of them takes the next value the scope gives, and an entry between them that nothing names is not asked again, whose choice would change nothing. One search does so [`CHOSEN_AGAIN`] times at most.
    fn fill<B: Bound>(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<B>,
        holes: Option<&[Term]>,
        named: &[BTreeSet<usize>],
        values: &mut Vec<Term>,
    ) -> Result<Filled, Error> {
        let place = values.len();
        let mut cursor = telescope.cursor();
        for value in values.iter() {
            cursor.advance(value.clone());
        }
        let Some(Entry { domain, .. }) = cursor.entry() else {
            return Ok(Filled::Whole);
        };
        let hole = holes.map(|holes| zonk_solved_term_metas(context, &holes[place]));
        let solved = hole.as_ref().is_some_and(|hole| !hole.has_metavar());
        // A proposition's proofs are one, so another in the place of one is no other choice.
        let reduced = reduce_with(context, &domain)?;
        let proof = is_prop(context, &reduced)?;

        let mut rests_on = named[place].clone();
        // How many of the scope's values were tried, once what is made was.
        let mut given = None;
        let mut chosen = false;
        loop {
            if chosen {
                if self.chosen_again == CHOSEN_AGAIN {
                    return Ok(Filled::Short(rests_on));
                }
                self.chosen_again += 1;
            }
            let turn = given;
            given = Some(turn.map_or(0, |tried| tried + 1));
            let mut out = false;
            let whole = kept_where_found(context, |context| {
                let candidate = match (&hole, turn) {
                    (Some(value), None) if solved => {
                        (!self.is_barred(value)).then(|| value.clone())
                    }
                    (_, None) => self.made(context, &domain)?,
                    (_, Some(tried)) => {
                        let value = match solved || (proof && tried > 0) {
                            true => None,
                            false => self.given(context, &domain, tried)?,
                        };
                        out = value.is_none();
                        value
                    }
                };
                let Some(value) = candidate else {
                    return Ok(None);
                };
                // A value that rests on a carrier names a local the hole was not born under, and stands in the literal alone.
                if let Some(hole) = &hole
                    && !solved
                    && !self.rests_on_a_carrier(&value)
                    && !matches!(compared(context, &domain, hole, &value)?, Outcome::Converts)
                {
                    return Ok(None);
                }
                values.push(value);
                chosen = true;
                match recurse(|| self.fill(context, telescope, holes, named, values))? {
                    Filled::Whole => Ok(Some(())),
                    Filled::Short(on) => {
                        values.truncate(place);
                        out = !on.contains(&place);
                        if out {
                            rests_on = on;
                        } else {
                            rests_on.extend(on.into_iter().filter(|other| *other != place));
                        }
                        Ok(None)
                    }
                }
            })?;
            if whole.is_some() {
                return Ok(Filled::Whole);
            }
            if out {
                return Ok(Filled::Short(rests_on));
            }
        }
    }

    fn rests_on_a_carrier(&self, value: &Term) -> bool {
        self.carriers
            .iter()
            .any(|(_, name, _)| value.mentions_free(name))
    }

    /// A value of `type_` the scope gives, the innermost parameter's first, past the first `past` it gives.
    fn given(
        &mut self,
        context: &mut Context,
        type_: &Term,
        past: usize,
    ) -> Result<Option<Term>, Error> {
        let type_ = reduce_with(context, type_)?;
        let mut past = past;
        for (_, name, own) in self.opened.clone().into_iter().rev() {
            if self.applying.contains(&name) {
                continue;
            }
            let part = Term::free_var(&name);
            let mut reached = Reached {
                root: name,
                opened: Vec::new(),
                path: Vec::new(),
                past,
                stuck: false,
            };
            if let Some(value) = self.part(context, &mut reached, part, &own, &type_)? {
                return Ok(Some(value));
            }
            past = reached.past;
        }

        Ok(None)
    }

    /// `part`, at `own`, where it is a value of `type_`, and otherwise the first of its fields, its components or its answers that is one.
    fn part(
        &mut self,
        context: &mut Context,
        reached: &mut Reached,
        part: Term,
        own: &Term,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        recurse(|| {
            step(context, own)?;
            let itself = kept_where_found(context, |context| {
                let found = self.fitting(
                    context,
                    |context| {
                        subsume_outcome(context, own, type_, None, None)
                            .map_err(|error| spent_comparing(error, own, type_))
                    },
                    |search, context| search.along(context, reached),
                )?;

                Ok(found.filter(|_| reached.asked()))
            })?;
            if itself.is_some() {
                return Ok(itself);
            }

            let own = reduce_with(context, own)?;
            match &*own {
                Subterm::StructType(record)
                    if kept_out_by(&reached.opened, record.name, &own).is_none() =>
                {
                    let fields = fields_of(context, record)?;
                    reached.opened.push((record.name, own.clone()));
                    let found = self.within(context, reached, &fields, type_, |index| {
                        (
                            Step::Field(record.name, index),
                            Term::proj_struct(part.clone(), record.name, index),
                        )
                    });
                    reached.opened.pop();

                    found
                }
                Subterm::TupleType(TupleType { telescope }) => {
                    self.within(context, reached, telescope, type_, |index| {
                        (Step::Component(index), Term::proj(part.clone(), index))
                    })
                }
                Subterm::FuncType(FuncType { telescope }) => {
                    let around = mem::take(&mut reached.stuck);
                    let (holes, _) = holes(context, telescope);
                    let mut found =
                        self.applied(context, reached, &part, telescope, holes, type_)?;
                    if found.is_none() && reached.stuck {
                        reached.stuck = false;
                        found = kept_where_found(context, |context| {
                            let root = reached.root;
                            let arguments = self
                                .beside(root, |search| search.entries(context, telescope, None))?;
                            let Some(arguments) = arguments else {
                                return Ok(None);
                            };

                            self.applied(context, reached, &part, telescope, arguments, type_)
                        })?;
                    }
                    reached.stuck |= around;

                    Ok(found)
                }
                _ => {
                    reached.stuck |= stuck_on_a_hole(&own);
                    Ok(None)
                }
            }
        })
    }

    /// [`Search::part`] of `part`, a function over `telescope`, applied to `arguments`, at what it answers of them.
    fn applied(
        &mut self,
        context: &mut Context,
        reached: &mut Reached,
        part: &Term,
        telescope: &Telescope<Term>,
        arguments: Vec<Term>,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        let answer = telescope.open(&arguments.iter().collect::<Vec<_>>());
        let applied = Term::apply_marked(
            part.clone(),
            telescope.marks().into_iter().zip(arguments.iter().cloned()),
        );
        reached
            .path
            .push(Step::Applied(telescope.clone(), arguments));
        let found = self.part(context, reached, applied, &answer, type_);
        reached.path.pop();

        found
    }

    /// What `build` builds with the parameter `root` set aside, as one that is applied is while its arguments are built.
    fn beside<T>(
        &mut self,
        root: Free,
        build: impl FnOnce(&mut Self) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        self.applying.push(root);
        let barren = mem::take(&mut self.barren);
        let built = build(self);
        self.barren = barren;
        self.applying.pop();

        built
    }

    /// [`Search::part`] over the entries of `fields`, `step` saying how each is read off the part that holds them.
    fn within<B: Bound>(
        &mut self,
        context: &mut Context,
        reached: &mut Reached,
        fields: &Telescope<B>,
        type_: &Term,
        step: impl Fn(usize) -> (Step, Term),
    ) -> Result<Option<Term>, Error> {
        let mut cursor = fields.cursor();
        let mut index = 0;
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let (taken, held) = step(index);
            reached.path.push(taken);
            let found = self.part(context, reached, held.clone(), &domain, type_);
            reached.path.pop();
            if let Some(value) = found? {
                return Ok(Some(value));
            }
            cursor.advance(held);
            index += 1;
        }

        Ok(None)
    }

    /// The part `reached` stands at, each function on the way applied to a value of each parameter, the parameter itself set aside.
    fn along(&mut self, context: &mut Context, reached: &Reached) -> Result<Option<Term>, Error> {
        self.beside(reached.root, |search| search.walked(context, reached))
    }

    fn walked(&mut self, context: &mut Context, reached: &Reached) -> Result<Option<Term>, Error> {
        let mut part = Term::free_var(&reached.root);
        for step in &reached.path {
            part = match step {
                Step::Component(index) => Term::proj(part, *index),
                Step::Field(record, index) => Term::proj_struct(part, *record, *index),
                Step::Applied(telescope, holes) => {
                    let Some(arguments) = self.entries(context, telescope, Some(holes))? else {
                        return Ok(None);
                    };
                    Term::apply_marked(part, telescope.marks().into_iter().zip(arguments))
                }
            };
        }

        Ok(Some(part))
    }
}

/// Where a walk of what a parameter holds stands.
struct Reached {
    /// The parameter.
    root: Free,
    /// The structures opened on the way, as [`Search::entered`] holds those being built.
    opened: Vec<(Global, Term)>,
    /// The steps from the parameter to the part.
    path: Vec<Step>,
    /// How many values are still to be passed over.
    past: usize,
    /// Whether a type met since the innermost function was applied to holes is stuck on one ([`stuck_on_a_hole`]), so that a value of each argument may show more of it.
    stuck: bool,
}

impl Reached {
    /// Whether the value met here is the one asked for, and no longer one to pass over.
    fn asked(&mut self) -> bool {
        match self.past {
            0 => true,
            past => {
                self.past = past - 1;
                false
            }
        }
    }
}

/// Charge the declaration one step of the search, taken at `type_`: reducing what it reads is charged by reduction, and a type that reduces to itself would be searched for nothing.
fn step(context: &Context, type_: &Term) -> Result<(), Error> {
    context.spend(Cost::STEP).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(type_.clone(), refusal)
        })
    })
}

/// The fields of `record`, a structure a type names, at its instance.
fn fields_of(context: &mut Context, record: &StructType) -> Result<Telescope<()>, Error> {
    context
        .struct_facet(&record.name, &record.universes, |at| {
            at.fields_at(&record.params)
        })
        .expect("a structure a type names is declared")
        .map_err(Error::from)
}

/// The payload of the constructor `tag` of `family`, a family a type names, at its instance, ending in what the constructor targets.
fn payload_of(
    context: &mut Context,
    family: &InductType,
    tag: &Atom,
) -> Result<Telescope<Vec<Term>>, Error> {
    context
        .induct_facet(&family.name, &family.universes, |at| {
            at.payload(tag, &family.params)
                .expect("a constructor of a declared family")
        })
        .expect("a family a type names is declared")
        .map_err(Error::from)
}

/// The instance of its family that `head`, what a match takes apart, stands at: `None` where typing it alone does not say, a name an arm binds among what it holds.
fn taken_apart(context: &mut Context, head: &Term) -> Result<Option<InductType>, Error> {
    let head = embed(&zonk_solved_term_metas(context, head));
    let mark = context.solution_mark();
    let typed = context.with_oracle(|context| elaborate(context, &head, Mode::Infer));
    let type_ = match typed {
        Ok((_, type_)) => Ok(Some(zonk_solved_term_metas(context, &type_))),
        Err(refusal) if refusal.is_exhausted() => Err(refusal),
        Err(_) => Ok(None),
    };
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    let Some(type_) = type_?.filter(|type_| !type_.has_metavar()) else {
        return Ok(None);
    };

    Ok(match &*reduce_with(context, &type_)? {
        Subterm::InductType(family) => Some(family.clone()),
        _ => None,
    })
}

/// A hole for each entry of `telescope`, and what it ends in at them.
pub fn holes<B: Bound>(context: &mut Context, telescope: &Telescope<B>) -> (Vec<Term>, B) {
    let mut holes = Vec::new();
    let mut cursor = telescope.cursor();
    while let Some(Entry { domain, .. }) = cursor.entry() {
        let hole = context.fresh_hole_metavar(domain, None);
        holes.push(hole.clone());
        cursor.advance(hole);
    }

    (holes, cursor.body().expect("a cursor past every entry"))
}

/// Whether `type_`, reduced, may come to more once the holes it holds are filled: a call, a match, a projection or an operation, and one that ends in no local, which nothing unfolds. A call that comes to a match on a hole is read back as the call, so the hole may stand in an argument.
fn stuck_on_a_hole(type_: &Term) -> bool {
    let waits = match &**type_ {
        Subterm::Apply(_) | Subterm::Match(_) | Subterm::Proj(_) => true,
        Subterm::Intrinsic(operation) => !operation.is_type_former(),
        _ => false,
    };

    waits && type_.has_metavar() && !matches!(&**stopped_at(type_), Subterm::Var(_))
}

/// What comparing `one` with `another` at `type_` tells, what it solves kept.
fn compared(
    context: &mut Context,
    type_: &Term,
    one: &Term,
    another: &Term,
) -> Result<Outcome, Error> {
    convert_outcome(context, type_, one, another)
        .map_err(|error| spent_comparing(error, one, another))
}

fn spent_comparing(error: ReduceError, one: &Term, another: &Term) -> Error {
    Error::from_reduce(error, |refusal| {
        Error::convert_exhausted(one.clone(), another.clone(), refusal)
    })
}

/// The place among the `entered` ones of the one that keeps `former` from being entered at `instance` inside them, and `None` where it may be: anywhere where none of them is it, and otherwise at a proper part of the instance it was last entered at, so each former's instances shrink along a path of the search and the search ends. Met again at the same instance it is data that never ends, which has no value.
fn kept_out_by(entered: &[(Global, Term)], former: Global, instance: &Term) -> Option<usize> {
    let place = entered.iter().rposition(|(name, _)| *name == former)?;
    let (_, outer) = &entered[place];

    (outer == instance || !outer.mentions_term(instance)).then_some(place)
}
