//! The inhabitant of a member of a recursion not shown to end: a value of what the member answers, found here and written beside it, which the certifier types ([A recursion not shown to end answers a type that has a value](../../documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).
//!
//! **A search, and nothing rests on it.** What it finds is elaborated whole at the member's type, as written code is, and typed again by the certifier; one that falls short refuses a program and admits none.
//!
//! **An arm is read before anything is searched for** ([`ValueFrom`]), but for a literal of the type and the carrier of an effect, which cost nothing: what an arm answers is written, and typed already where it stands, where a search may spend the budget on a value nobody wrote. Which is found is no part of what a loop is, since nothing runs a value and no reduction opens a loop.
//!
//! **It runs before the declaration's levels close, while the members are locals**, so a value that fits only where one level is no higher than another states that of the declaration, as an arm of the member answering it does. One that no levels are found for is none, and so is one that touches a `Sort` the declaration leaves to its caller ([`SortsMay`]). What the type's formers build is tried before what the scope gives, so a level is tied to a parameter's only where nothing else is a value.

use {
    crate::{
        Context, Entailed, Error, Expectation, Mode, Outcome, Sought, Spines, Trivial,
        UniverseStateToken, WrittenSorts, convert_outcome, elaborate, entail, hold_spines, is_prop,
        reduce_with, subsume_outcome, trivially_inhabited, zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Advance, Apply, Atom, Bound, Build, Carrier, Cases, Cost, Cursor, Entry, Exhaustion, Field,
        Free, Func, FuncType, Global, InductType, Intrinsic, Match, Nat, Proj, Quality,
        ReduceError, StructType, Subterm, Telescope, Term, TupleType, method_labels,
    },
    curios_num::{Binary, Floating},
    curios_rules::stopped_at,
    curios_surface::embed,
    curios_tracing::profile,
    std::{
        collections::{BTreeSet, HashMap, HashSet},
        mem,
    },
};

/// How often one search chooses an entry again. A proof that rests on several entries is asked at every choice of them together, `n^k` for `k` entries of `n` values each, so a type that has no value would otherwise spend the declaration's budget before it was refused.
const CHOSEN_AGAIN: usize = 1024;

/// How often one search asks the scope for a value of a type on the way to one. `f(g(a))` is had so, and is what a proof about it needs; `k` functions from a type to itself and nothing at it would be tried in every order, `k!` of them.
const ASKED_AGAIN: usize = 256;

/// How a member is asked for a value.
#[derive(Debug, Clone, Copy)]
pub struct ValueAsked {
    pub from: ValueFrom,
    pub sorts: SortsMay,
}

/// What a value may make of the sorts the declaration leaves to a caller, as its signatures and its bodies have them by the time one is looked for.
///
/// **One the declaration rests on leaves them as they are.** An author's own term may hold two of them one, an arm among the rest, and has by then. A value made here is one nobody wrote: a pair it held one would refuse a caller for what no text of the declaration says, and which pair that is would go by the order of the parameters. The other two are asked for the refusal's sake alone, to say what stands in the way.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SortsMay {
    Stand,
    BeOne,
    BeDecided,
}

/// Where a member's value is looked for.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum ValueFrom {
    /// What stands at its type with nothing looked for: a literal, or the carrier of an effect.
    AtHand,
    /// What an arm of its body answers, naming nothing the arm binds.
    Arms,
    /// What its type is built of, and what the scope gives.
    Search,
    /// What an arm answers, a value put for each thing the arm binds.
    ArmsFilled,
}

/// What looking for a member's value came to.
pub enum Sighted {
    /// A function literal over the carriers of effects the value rests on, elaborated, holding no hole, and naming each other member it rests on.
    Value(Term),
    /// None was found, and how the search fell short of its end, where it did.
    Nothing(CutShort),
}

/// How a search for a value fell short of its end, so that what it did not find may be there all the same: nothing in it where it came to its end.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct CutShort {
    /// After how many choices it stopped, where it did.
    pub choices: Option<usize>,
    /// Whether a proof it needed was given up on, the prover stopped at a bound of its own.
    pub on_a_proof: bool,
}

impl CutShort {
    /// What `self` says, and `later`, a search for the same value after it, where it says nothing.
    pub fn joined(self, later: Self) -> Self {
        Self {
            choices: self.choices.or(later.choices),
            on_a_proof: self.on_a_proof || later.on_a_proof,
        }
    }
}

/// The inhabitant of a member at `type_` of body `body`, as `asking` has it looked for. It names none of `barred`, the member's own local and those of the members with no value it may rest on.
pub fn inhabitant(
    context: &mut Context,
    asking: ValueAsked,
    barred: &[Free],
    type_: &Term,
    body: &Term,
) -> Result<Sighted, Error> {
    profile!("inhabitant");
    let mut search = Search {
        asking,
        written: context.universes().written_sorts(),
        barred,
        opened: Vec::new(),
        defined: Vec::new(),
        carriers: Vec::new(),
        entered: Vec::new(),
        applying: Vec::new(),
        made: HashMap::new(),
        barren: HashMap::new(),
        kept_out: BTreeSet::new(),
        chosen_again: 0,
        asked_again: 0,
        stopped: false,
        gave_up: false,
        refused: false,
        unmet: Vec::new(),
    };
    // The carriers the search assumes are the literal's own to bind, so none is in scope past it.
    let found = context.with_frame(|context| {
        let value = match asking.from {
            ValueFrom::AtHand | ValueFrom::Search => search.sought(context, type_)?,
            ValueFrom::Arms | ValueFrom::ArmsFilled => search.answered(context, type_, body)?,
        };

        match value {
            Some(value) => search.literal(context, &value, type_),
            None => Ok(None),
        }
    })?;

    Ok(match found {
        Some(value) => Sighted::Value(value),
        None => Sighted::Nothing(CutShort {
            choices: search
                .stopped
                .then_some(search.chosen_again + search.asked_again),
            on_a_proof: search.gave_up,
        }),
    })
}

/// What `find` finds, with what finding it solved: all of that undone where it finds nothing or is refused.
pub fn kept_where_found<T>(
    context: &mut Context,
    find: impl FnOnce(&mut Context) -> Result<Option<T>, Error>,
) -> Result<Option<T>, Error> {
    context.kept_where(find, Option::is_some)
}

/// What a search is within, as [`Search::entered`] holds it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Within {
    /// A family or a structure, being built at an instance.
    Former(Global),
    /// The scope, being asked for a value of a type.
    Scope,
}

struct Search<'b> {
    asking: ValueAsked,
    /// What the declaration made of the sorts it writes before a value was looked for ([`Search::keeps_the_signature`]).
    written: WrittenSorts,
    /// The members no value names.
    barred: &'b [Free],
    /// The parameters of the functions being built, outermost first, each at its type: what the scope gives.
    opened: Vec<(Plicity, Free, Term)>,
    /// What the blocks being read bind, each name at its type and as what it stands for, defined in scope: a value found under one states those it names ([`Search::stating`]).
    defined: Vec<(Free, Term, Term)>,
    /// Each carrier of an effect a value rests on, as the local standing for it at its type.
    carriers: Vec<(Plicity, Free, Term)>,
    /// The families and structures being built, each at the instance asked, and the types the scope is being asked a value of: each entered where none of them keeps it out ([`Search::entering`]).
    entered: Vec<(Within, Term)>,
    /// The parameters being applied, each set aside while its arguments are built.
    applying: Vec<Free>,
    /// The value made of each type asked so far, those that name a parameter since left dropped as it is.
    made: HashMap<Term, Term>,
    /// Each type asked so far of which none is made, by the places in `entered` that rests on ([`Search::kept_out`]): dropped as one of them is left, and set aside while the scope gives what it did not, or gives less.
    barren: HashMap<Term, BTreeSet<usize>>,
    /// The places in `entered` of those that kept a former from being entered, in what is being made.
    kept_out: BTreeSet<usize>,
    /// How often an entry was chosen again, [`CHOSEN_AGAIN`] at most.
    chosen_again: usize,
    /// How often the scope was asked for a value of a type on the way to one, [`ASKED_AGAIN`] at most.
    asked_again: usize,
    /// Whether either count kept something from being tried.
    stopped: bool,
    /// Whether the prover stopped short of its end on a proof asked for.
    gave_up: bool,
    /// Whether the answer read last was typed by itself and refused, so that whatever holds it where it stands is refused with it ([`Search::answered`]).
    refused: bool,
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

    /// Whether the declaration, with what the value being tried solved of it since `stood`, keeps of its signatures what this asking holds a value to: the sorts they leave to a caller ([`SortsMay`]), and levels some assignment meets, since a definition no levels are found for is refused, so that a value that would have it so is none and the next is tried. A level is nothing a signature promises: nobody writes one, and it is worked out from the whole of a definition.
    fn keeps_the_signature(&self, context: &Context, stood: &UniverseStateToken) -> bool {
        let universes = context.universes();
        if universes.state_token().requires_the_same_as(stood) {
            return true;
        }
        let sorts = universes.written_sorts();
        let kept = match self.asking.sorts {
            SortsMay::Stand => sorts == self.written,
            SortsMay::BeOne => sorts.decided == self.written.decided,
            SortsMay::BeDecided => true,
        };

        kept && universes.consistent()
    }

    /// `value` with a `let` ahead of it for each of what the blocks bound since `around` that it names, or that one it names does.
    fn stating(&self, around: usize, value: Term) -> Term {
        let mut named = Vec::<&(Free, Term, Term)>::new();
        for bound in self.defined[around..].iter().rev() {
            let (name, _, _) = bound;
            if value.mentions_free(name)
                || named
                    .iter()
                    .any(|(_, type_, stood)| type_.mentions_free(name) || stood.mentions_free(name))
            {
                named.push(bound);
            }
        }

        Term::let_block(named.into_iter().rev().cloned().collect(), value)
    }

    /// The function literal of `value`, a term at `type_`, over each of the carriers it rests on, one the type of another names among them, elaborated as written code is and what that solves kept: `None`, and all of it undone, where `value` is none of `type_`, where a hole of it stands open or where the declaration would no longer keep what its signatures promise. The carriers stand in the order each was met, so a type names those before it alone.
    fn literal(
        &mut self,
        context: &mut Context,
        value: &Term,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        profile!("inhabitant::literal");
        let value = self.stating(0, value.clone());
        let mut bound = Vec::<(Plicity, Free, Term)>::new();
        for carrier in self.carriers.iter().rev() {
            let (_, name, _) = carrier;
            if value.mentions_free(name)
                || bound.iter().any(|(_, _, type_)| type_.mentions_free(name))
            {
                bound.push(carrier.clone());
            }
        }
        bound.reverse();
        let candidate = Term::func_marked(bound.clone(), value);
        let candidate = embed(&zonk_solved_term_metas(context, &candidate));
        let type_ = Term::func_type_marked(bound, type_.clone());

        kept_where_found(context, |context| {
            let stood = context.universes().state_token();
            let elaborated = context.with_oracle(|context| {
                elaborate(context, &candidate, Mode::Check(Expectation::own(type_)))
            });
            match elaborated {
                Ok((value, _)) => {
                    let value = zonk_solved_term_metas(context, &value);
                    let kept = !value.has_metavar() && self.keeps_the_signature(context, &stood);
                    Ok(kept.then_some(value))
                }
                Err(refusal) if refusal.is_exhausted() => Err(refusal),
                Err(_) => Ok(None),
            }
        })
    }

    /// What an arm of `body` answers that is a value of `type_`, the first that is one, read past a block's bindings and a lambda applied on the spot, with what each binds in scope ([`Search::under`]), under the parameters of a lambda, and in what follows a `!` ([`Search::continued`]).
    ///
    /// **An arm's answer is a value only where it is one of the parameters alone.** What the arm's guard establishes holds in the arm, so an answer typed under it and not without it is none.
    ///
    /// **What follows a `!` is read before the `!` is tried around it**, so an arm of many is elaborated once and not again from each. An answer typed by itself and refused is refused in whatever holds it, which is then not tried. The whole is tried where the answer was not: it names what the `!` binds, or a match stands between, whose arm may know what the answer needs.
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
                self.refused = false;

                found
            }
            Subterm::Let(block) => self.under(context, |search, context| {
                let mut names = Vec::with_capacity(block.bindings().len());
                for (index, binding) in block.bindings().iter().enumerate() {
                    let before = names.iter().collect::<Vec<_>>();
                    let type_ = binding.type_().instantiate(&before);
                    let value = binding.value().instantiate(&before);
                    names.push(search.bind(context, block.tail().hint(index), type_, value));
                }

                search.answered(
                    context,
                    type_,
                    &block.tail().open(&names.iter().collect::<Vec<_>>()),
                )
            }),
            Subterm::Apply(Apply { head, arguments })
                if let Subterm::Func(Func { telescope }) = &**head
                    && telescope.len() == arguments.len() =>
            {
                self.under(context, |search, context| {
                    let mut cursor = telescope.cursor();
                    for argument in arguments {
                        let entry = cursor.entry().expect("an argument for each parameter");
                        let hint = entry.hint;
                        let name = search.bind(context, hint, entry.domain, argument.term.clone());
                        cursor.advance(name);
                    }
                    let applied = cursor.body().expect("a cursor past every entry");

                    search.answered(context, type_, &applied)
                })
            }
            _ => {
                self.refused = false;
                if let Subterm::Func(Func { telescope: lambda }) = &**body
                    && let Subterm::FuncType(FuncType { telescope }) =
                        &*reduce_with(context, type_)?
                    && lambda.len() == telescope.len()
                {
                    let value =
                        self.function(context, telescope, |search, context, binders, answer| {
                            search.answered(context, answer, &lambda.open(binders))
                        })?;
                    if value.is_some() {
                        return Ok(value);
                    }
                }
                let answer = zonk_solved_term_metas(context, body);
                let follows = self.continued(context, type_, &answer)?;
                if follows.is_some() || self.refused || self.is_barred(&answer) {
                    return Ok(follows);
                }
                let fits = self.literal(context, &answer, type_)?.is_some();
                self.refused = !fits;

                Ok(fits.then_some(answer))
            }
        })
    }

    /// What `find` finds with what it binds ([`Search::bind`]) in scope, stating those it names.
    ///
    /// **A block is read as one, and none of what it binds is put in place of its name.** Each may name the one before it more than once, so written out the last of a run of them is as large as two to their count.
    fn under(
        &mut self,
        context: &mut Context,
        find: impl FnOnce(&mut Self, &mut Context) -> Result<Option<Term>, Error>,
    ) -> Result<Option<Term>, Error> {
        let (around, unmet, carriers) = (self.defined.len(), self.unmet.len(), self.carriers.len());
        let found = context.with_frame(|context| {
            Ok::<_, Error>(
                find(self, context)?.map(|value| zonk_solved_term_metas(context, &value)),
            )
        });
        let found = found.map(|found| found.map(|value| self.stating(around, value)));
        self.outlive(context, carriers);
        let names = self
            .defined
            .drain(around..)
            .map(|(name, _, _)| name)
            .collect::<Vec<_>>();
        self.forget(&names);
        self.unmet.truncate(unmet);

        found
    }

    /// A name of `hint` in scope at `type_`, standing for `value`: one no answer may hold where what it stands for names what none may.
    fn bind(
        &mut self,
        context: &mut Context,
        hint: Option<&str>,
        type_: Term,
        value: Term,
    ) -> Term {
        let name = context.fresh(hint);
        if self.is_barred(&type_) || self.is_barred(&value) {
            self.unmet.push(name);
        }
        context.define_assuming(&name, &type_, &value);
        self.defined.push((name, type_, value));

        Term::free_var(&name)
    }

    /// The carriers met since `around` assumed again past the frame they were met in: each stands at a type that names nothing of that frame.
    fn outlive(&self, context: &mut Context, around: usize) {
        for (_, name, type_) in &self.carriers[around..] {
            context.assume(name, type_);
        }
    }

    /// Drop what is held of the types and values that name one of `names`, which are in scope no longer.
    fn forget(&mut self, names: &[Free]) {
        let names_one = |term: &Term| names.iter().any(|name| term.mentions_free(name));
        self.made
            .retain(|type_, made| !names_one(type_) && !names_one(made));
        self.barren.retain(|type_, _| !names_one(type_));
    }

    /// [`Search::answered`] of what follows a `!`, where `call` is one: an arm there is an arm of the loop, as it reads to whoever wrote it, and what it answers is typed at the loop's own type, as any arm's is. A function handed to any other call is an argument, and answers what that call makes of it.
    fn continued(
        &mut self,
        context: &mut Context,
        type_: &Term,
        call: &Term,
    ) -> Result<Option<Term>, Error> {
        let Some(telescope) = continuation(context, call) else {
            return Ok(None);
        };
        let around = self.unmet.len();
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let binder = self.standing(context, Some(&domain))?;
            cursor.advance(binder);
        }
        let answer = cursor.body().expect("a cursor past every entry");
        let found = self.answered(context, type_, &answer);
        self.unmet.truncate(around);

        found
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
                let family = match self.asking.from {
                    ValueFrom::ArmsFilled => taken_apart(context, head)?,
                    ValueFrom::AtHand | ValueFrom::Arms | ValueFrom::Search => None,
                };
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

    /// What stands for an arm's binder at `domain`, so that what the arm answers names nothing the arm binds: a value of its type where one is put for it ([`ValueFrom::ArmsFilled`]), and a name no answer may hold where none is, where it has none, or where its type is not known.
    fn standing(&mut self, context: &mut Context, domain: Option<&Term>) -> Result<Term, Error> {
        if self.asking.from == ValueFrom::ArmsFilled
            && let Some(domain) = domain
            && !self.is_barred(domain)
            && let Some(value) = self.value(context, domain)?
        {
            return Ok(value);
        }
        let name = context.fresh(None);
        self.unmet.push(name);

        Ok(Term::free_var(&name))
    }

    /// A value of what a member at `type_` answers, under its parameters: one that is at hand where that is what is asked ([`ValueFrom::AtHand`]).
    fn sought(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        match &*reduce_with(context, type_)? {
            Subterm::FuncType(FuncType { telescope }) => {
                self.function(context, telescope, |search, context, _, answer| {
                    search.sought(context, answer)
                })
            }
            _ if self.asking.from != ValueFrom::AtHand => self.value(context, type_),
            Subterm::Intrinsic(_) => self.made(context, type_),
            _ => Ok(None),
        }
    }

    /// A value of `type_`: for a proposition the prover's, then one its formers build, then one the scope gives.
    fn value(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        recurse(|| {
            if let Some(made) = self.made(context, type_)? {
                return Ok(Some(made));
            }

            self.first_given(context, type_)
        })
    }

    /// The first value of `type_` the scope gives.
    fn first_given(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        self.entering(Within::Scope, type_, |search| {
            search.given(context, type_, 0)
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
                    Entailed::Refused(refusal) => {
                        self.gave_up |= refusal.is_cut_short();
                        return Ok(None);
                    }
                },
            };
            let proof = zonk_solved_term_metas(context, &proof);

            Ok((!self.is_barred(&proof)).then_some(proof))
        })
    }

    /// A value of `type_`, reduced, built from its formers.
    fn built(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        match &**type_ {
            Subterm::Intrinsic(
                Intrinsic::IoType(_)
                | Intrinsic::BoxType(_)
                | Intrinsic::LatchType
                | Intrinsic::HandleType,
            ) => Ok(Some(self.carrier(context, type_))),
            Subterm::Intrinsic(_) => Ok(first_literal(type_)),
            // `{}` is data, so a value of `Type` alone: one at a sort the declaration leaves to its caller has none at `Prop`.
            Subterm::Sort(sort) if matches!(sort.quality, Quality::Type) => {
                Ok(Some(Term::tuple_type_unit()))
            }
            Subterm::FuncType(FuncType { telescope }) => {
                let barren = match self.brings_nothing(context, telescope) {
                    true => None,
                    false => Some(mem::take(&mut self.barren)),
                };
                let built = self.function(context, telescope, |search, context, _, answer| {
                    search.value(context, answer)
                });
                if let Some(barren) = barren {
                    self.barren = barren;
                }

                built
            }
            Subterm::TupleType(TupleType { telescope }) => {
                Ok(self.entries(context, telescope, None)?.map(Term::tuple))
            }
            Subterm::InductType(family) => {
                self.entering(Within::Former(family.name), type_, |search| {
                    search.constructed(context, family)
                })
            }
            Subterm::StructType(record) => {
                let fields = fields_of(context, record)?;
                let built = self.entering(Within::Former(record.name), type_, |search| {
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

    /// Whether a function over `telescope` hands nothing a value could be made of that is not had outside it: each parameter stands at a type that has a literal, or that a value was made of already, or that a parameter in scope stands at. Under such a function a type that names none of its parameters has a value only where it has one outside, that value standing for the parameter in it: so what has none stays without one under the next, and a type that holds functions at each of sixty levels is asked once at each.
    ///
    /// Nothing is looked for to tell. A value of a parameter's type may cost what the budget holds, and no value of the function needs one.
    fn brings_nothing(&self, context: &mut Context, telescope: &Telescope<Term>) -> bool {
        let mut nothing = true;
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            nothing &= first_literal(&domain).is_some()
                || self.made.contains_key(&domain)
                || self
                    .opened
                    .iter()
                    .any(|(_, name, own)| *own == domain && !self.applying.contains(name));
            cursor.advance_fresh(|hint| context.fresh(hint));
        }

        nothing
    }

    /// A lambda over `telescope`, its parameters given while `build` builds what it answers, handed those and the type.
    fn function(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<Term>,
        build: impl FnOnce(&mut Self, &mut Context, &[&Term], &Term) -> Result<Option<Term>, Error>,
    ) -> Result<Option<Term>, Error> {
        let around = self.opened.len();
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
        // A carrier is closed over the parameters it was met under, so it stands past them.
        self.outlive(context, carriers);
        let parameters = self.opened.split_off(around);
        let names = parameters
            .iter()
            .map(|(_, binder, _)| *binder)
            .collect::<Vec<_>>();
        self.forget(&names);

        Ok(answered?.map(|value| Term::func_marked(parameters, value)))
    }

    /// The local standing for `carrier`, an effect's, at the parameters opened around it: the one value taken without a term, as the certifier takes it. It is in scope from here on, so a type that names it is one an index may be found at.
    fn carrier(&mut self, context: &mut Context, carrier: &Term) -> Term {
        let name = context.fresh(None);
        let local = Term::free_var(&name);
        // What a block binds is stated within the literal the carrier is a parameter of, so a type is read by what each stands for, and before it is closed: that may name a parameter ahead of it.
        let carrier = context.by_value(carrier);
        let (type_, value) = match self.opened.is_empty() {
            true => (carrier, local),
            false => {
                let parameters = self
                    .opened
                    .iter()
                    .map(|(mark, binder, domain)| (*mark, *binder, context.by_value(domain)))
                    .collect::<Vec<_>>();
                let applied = parameters
                    .iter()
                    .map(|(mark, binder, _)| (*mark, Term::free_var(binder)))
                    .collect::<Vec<_>>();
                (
                    Term::func_type_marked(parameters, carrier),
                    Term::apply_marked(local, applied),
                )
            }
        };
        context.assume(&name, &type_);
        self.carriers.push((Plicity::Explicit, name, type_));

        value
    }

    /// What `find` finds within `within` at `instance`, where it may be entered: a former where none being built keeps it out ([`kept_out_by`]), and the scope but where it is being asked for a value of that type already, and was so [`ASKED_AGAIN`] times.
    fn entering<T>(
        &mut self,
        within: Within,
        instance: &Term,
        find: impl FnOnce(&mut Self) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        let keeps_out = match within {
            Within::Former(_) => kept_out_by(&self.entered, within, instance),
            Within::Scope => {
                let on_the_way = self
                    .entered
                    .iter()
                    .position(|(outer, asked)| *outer == within && asked == instance);
                let spent = self.asked_again == ASKED_AGAIN;
                if on_the_way.is_some() {
                    self.stopped |= spent;
                    self.asked_again += usize::from(!spent);
                }
                on_the_way.filter(|_| spent)
            }
        };
        if let Some(place) = keeps_out {
            self.kept_out.insert(place);
            return Ok(None);
        }
        let place = self.entered.len();
        self.entered.push((within, instance.clone()));
        let built = find(self);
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
    ///
    /// Nothing is built where what the comparison settles takes from what the signatures promise ([`Search::keeps_the_signature`]).
    fn fitting<T>(
        &mut self,
        context: &mut Context,
        compare: impl Fn(&mut Context) -> Result<Outcome, Error>,
        build: impl FnOnce(&mut Self, &mut Context) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        kept_where_found(context, |context| {
            let stood = context.universes().state_token();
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
            if !self.keeps_the_signature(context, &stood) {
                return Ok(None);
            }
            let Some(built) = build(self, context)? else {
                return Ok(None);
            };
            let holds = matches!(before, Outcome::Converts)
                || matches!(compare(context)?, Outcome::Converts)
                    && self.keeps_the_signature(context, &stood);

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
                    self.stopped = true;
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
                            false if tried > 0 => self.given(context, &domain, tried)?,
                            false => self.first_given(context, &domain)?,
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
                walked: HashSet::new(),
                kept_out: false,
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
            let once = reached.walks_once(type_);
            if once && reached.walked.contains(own) {
                return Ok(None);
            }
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

            let around = mem::take(&mut reached.kept_out);
            let found = self.within_part(context, reached, &part, own, type_)?;
            if once && found.is_none() && !reached.kept_out {
                reached.walked.insert(own.clone());
            }
            reached.kept_out |= around;

            Ok(found)
        })
    }

    /// [`Search::part`] of what `part`, at `own`, holds or answers.
    fn within_part(
        &mut self,
        context: &mut Context,
        reached: &mut Reached,
        part: &Term,
        own: &Term,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        let own = reduce_with(context, own)?;
        match &*own {
            Subterm::StructType(record) => {
                if kept_out_by(&reached.opened, record.name, &own).is_some() {
                    reached.kept_out = true;
                    return Ok(None);
                }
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
                let mut found = self.applied(context, reached, part, telescope, holes, type_)?;
                if found.is_none() && reached.stuck {
                    reached.stuck = false;
                    found = kept_where_found(context, |context| {
                        let root = reached.root;
                        let arguments =
                            self.beside(root, |search| search.entries(context, telescope, None))?;
                        let Some(arguments) = arguments else {
                            return Ok(None);
                        };

                        self.applied(context, reached, part, telescope, arguments, type_)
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
    /// The types walked to their end, each of which gave nothing ([`Reached::walks_once`]).
    walked: HashSet<Term>,
    /// Whether a structure was not opened in what is being walked, one of `opened` keeping it out, so that a walk of it elsewhere may give what this one did not.
    kept_out: bool,
    /// The steps from the parameter to the part.
    path: Vec<Step>,
    /// How many values are still to be passed over.
    past: usize,
    /// Whether a type met since the innermost function was applied to holes is stuck on one ([`stuck_on_a_hole`]), so that a value of each argument may show more of it.
    stuck: bool,
}

impl Reached {
    /// Whether what a part gives of `type_` is told by the part's type alone, so that a type that gave nothing is not walked again, and a parameter whose fields double at each of sixty levels is walked once a level. It is not where values are being passed over, nor of a part of what a function answers, its type naming what the function is applied to, nor where `type_` names the parameter, one part of which may stand at another's type and not the next's.
    fn walks_once(&self, type_: &Term) -> bool {
        self.past == 0
            && !self
                .path
                .iter()
                .any(|step| matches!(step, Step::Applied(..)))
            && !type_.mentions_free(&self.root)
    }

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

/// The first literal of `type_`, where it is a type that has literals.
fn first_literal(type_: &Term) -> Option<Term> {
    let Subterm::Intrinsic(type_) = &**type_ else {
        return None;
    };
    let literal = match type_ {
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
        // An effect's carrier has none, and an operation standing unreduced, a type among them, is no former.
        _ => return None,
    };

    Some(Term::intrinsic(literal))
}

/// What follows a `!`, where `call` is what one is elaborated as: the function that `/std/ops/Monad`'s `bind` is handed last.
fn continuation(context: &Context, call: &Term) -> Option<Telescope<Term>> {
    let Subterm::Apply(Apply { head, arguments }) = &**call else {
        return None;
    };
    let Subterm::Proj(Proj {
        field: Field::Struct(concept, index),
        ..
    }) = &**head
    else {
        return None;
    };
    let bind = context.syntax().monad.bind;
    if *concept != Global::Authored(bind.concept.authored())
        || method_labels(context.struct_decl(concept)?).get(*index) != Some(&bind.field)
    {
        return None;
    }
    let Subterm::Func(Func { telescope }) = &*arguments.last()?.term else {
        return None;
    };

    Some(telescope.clone())
}

/// The instance of its family that `head`, what a match takes apart, stands at: `None` where typing it alone does not say, a name an arm binds among what it holds.
fn taken_apart(context: &mut Context, head: &Term) -> Result<Option<InductType>, Error> {
    let head = embed(&zonk_solved_term_metas(context, head));
    let type_ = context.retracting(|context| {
        let typed = context.with_oracle(|context| elaborate(context, &head, Mode::Infer));

        match typed {
            Ok((_, type_)) => Ok(Some(zonk_solved_term_metas(context, &type_))),
            Err(refusal) if refusal.is_exhausted() => Err(refusal),
            Err(_) => Ok(None),
        }
    });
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
fn kept_out_by<F: PartialEq>(entered: &[(F, Term)], former: F, instance: &Term) -> Option<usize> {
    let place = entered.iter().rposition(|(name, _)| *name == former)?;
    let (_, outer) = &entered[place];

    (outer == instance || !outer.mentions_term(instance)).then_some(place)
}
