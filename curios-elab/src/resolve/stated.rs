//! What function over types a witness is declared at, read against a type: which arguments of the type the function's value stands at, and how.
//!
//! **The witness says it.** `satisfy (@S: Type) -> Monad((A: Type) => Back(A, S))` states that a `Back` is a monad in its first argument, and a hole a `Monad` goal waits on is solved to that function where it meets a `Back`. A family's last arguments are taken for the value only where nothing answers: no goal asks what the function is, one that does is over another hole nothing gives a type, or no witness stands for it.

use {
    super::{
        KeyedBy, OpenedWitness, Probe, Reached, WitnessSignature, as_concept_app, commit_match,
        flex_head, key_beneath, keyed, may_declare, open_witness, premise_where,
        read_witness_signature, superclass_projections, withheld_at,
    },
    crate::{
        Context, Error, Guessed, HeldFrames, ParkedChoice, literal_may_be, reduce_with,
        stuck_on_metavar, zonk_solved_term_metas,
    },
    curios_common::{Plicity, Symbol},
    curios_core::{
        Apply, ArgumentSite, Build, Free, Global, HeadKey, InductType, Intrinsic, Metavar,
        MetavarId, MetavarOrigin, StructType, Subterm, Term, Universes, WitnessKey, WitnessOrigin,
    },
    std::{
        collections::{BTreeMap, BTreeSet, VecDeque},
        iter,
    },
};

/// What a type applies.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Former {
    /// A type former.
    Key(HeadKey),
    /// A variable of the enclosing scope, as `M` is under a `use Monad(M)` premise.
    Variable(Free),
}

/// A type, weak-head normal, as what it applies and the arguments of it, a family's parameters and then its indices.
pub struct Applied {
    type_: Term,
    former: Former,
    arguments: Vec<Term>,
}

impl Applied {
    /// `node` as a type former's: a nominal type, or a unary intrinsic former over its element, which rides inside the former's node. `None` for any other.
    pub fn of_node(node: &Subterm) -> Option<Self> {
        let arguments = match node {
            Subterm::InductType(node) => node.params.iter().chain(&node.indices).cloned().collect(),
            Subterm::StructType(node) => node.params.clone(),
            Subterm::Intrinsic(
                Intrinsic::IoType(element)
                | Intrinsic::ListType(element)
                | Intrinsic::BoxType(element),
            ) => vec![element.clone()],
            _ => return None,
        };
        let type_ = Term::from(node.clone());

        Some(Self {
            former: Former::Key(HeadKey::of_whnf(&type_)?),
            type_,
            arguments,
        })
    }

    /// `type_` as a type former's ([`Self::of_node`]) or a variable's ([`Self::of_variable`]). `None` where it applies nothing, as `Nat` and a type whose head is still open do.
    fn of(type_: &Term) -> Option<Self> {
        match &**type_ {
            Subterm::Apply(apply) => Self::of_variable(apply),
            node => Self::of_node(node),
        }
    }

    /// `apply` as a variable's application, a family that is a parameter. `None` for any other.
    pub fn of_variable(apply: &Apply) -> Option<Self> {
        let Subterm::Var(var) = &*apply.head else {
            return None;
        };

        Some(Self {
            former: Former::Variable(*var.as_free()?),
            type_: Subterm::Apply(apply.clone()).into(),
            arguments: apply.params().cloned().collect(),
        })
    }

    pub fn is_a_variables(&self) -> bool {
        matches!(self.former, Former::Variable(_))
    }

    pub fn type_(&self) -> &Term {
        &self.type_
    }

    pub fn arguments(&self) -> &[Term] {
        &self.arguments
    }

    /// The nominal family the type is of, and the instance it stands at. An intrinsic former carries none, and neither does a variable.
    pub fn family(&self) -> Option<(&Global, &Universes)> {
        match &*self.type_ {
            Subterm::InductType(InductType {
                name, universes, ..
            })
            | Subterm::StructType(StructType {
                name, universes, ..
            }) => Some((name, universes)),
            _ => None,
        }
    }

    /// The type with `arguments` in place of its own, as many as those, a nominal one at `instance` where one is given.
    pub fn at(&self, instance: Option<Universes>, mut arguments: Vec<Term>) -> Term {
        match &*self.type_ {
            Subterm::InductType(node) => {
                let mut node = node.clone();
                node.universes = instance.unwrap_or(node.universes);
                node.indices = arguments.split_off(node.params.len());
                node.params = arguments;
                Subterm::InductType(node).into()
            }
            Subterm::StructType(node) => {
                let mut node = node.clone();
                node.universes = instance.unwrap_or(node.universes);
                node.params = arguments;
                Subterm::StructType(node).into()
            }
            Subterm::Apply(apply) => {
                let mut apply = apply.clone();
                for (own, argument) in apply.arguments.iter_mut().zip(arguments) {
                    own.term = argument;
                }
                Subterm::Apply(apply).into()
            }
            Subterm::Intrinsic(node) => {
                let element = arguments.remove(0);
                Term::intrinsic(match node {
                    Intrinsic::IoType(_) => Intrinsic::IoType(element),
                    Intrinsic::ListType(_) => Intrinsic::ListType(element),
                    Intrinsic::BoxType(_) => Intrinsic::BoxType(element),
                    _ => unreachable!("`Applied::of_node` reads no other intrinsic"),
                })
            }
            _ => unreachable!("`Applied::of` reads no other type"),
        }
    }

    /// What `body`, a function's at `values`, holds at each argument of this type: the argument as the body has it where a value stands in it, and `None` where none does. `None` whole where the two apply different formers.
    fn places(&self, body: &Term, values: &[(Plicity, Free)]) -> Option<Vec<Option<Term>>> {
        let body = Self::of(body).filter(|body| {
            body.former == self.former && body.arguments.len() == self.arguments.len()
        })?;

        Some(
            body.arguments
                .into_iter()
                .map(|argument| {
                    values
                        .iter()
                        .any(|(_, value)| argument.mentions_free(value))
                        .then_some(argument)
                })
                .collect(),
        )
    }
}

/// Whether each argument a value stands in is that value and nothing more, as `A` is in `Back(A, S)` and is not in `Box({W, A})`.
fn bare(places: &[Option<Term>], values: &[(Plicity, Free)]) -> bool {
    places.iter().flatten().all(|place| {
        values
            .iter()
            .any(|(_, value)| *place == Term::free_var(value))
    })
}

/// How a witness's own parameters are opened as its function is read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Parameters {
    /// As variables: which arguments the value stands at is read so, with nothing minted.
    Named,
    /// As metavariables, which what the function is read against solves.
    Open,
}

/// A function over types a goal asks a witness at.
pub struct FunctionAsked {
    concept: Global,
    /// The parameters of the concept's application the function is, one but for a goal that names it twice.
    functions: Vec<usize>,
    /// The goal, and `None` for a `!`'s, which is not minted yet and asks nothing beside the function.
    goal: Option<Asking>,
}

/// The application of its concept a goal asks a witness of, or a superclass of one.
struct Asking {
    /// The metavariable the function is.
    function: MetavarId,
    universes: Universes,
    params: Vec<Term>,
    /// The types given to each parameter beside the function that is a hole as well, by the parameter's place.
    beside: Vec<(usize, Given)>,
    /// The types given to the families the other parameters name in a part, `?G` in `(X) => Option(?G(X))` where `?G(Nat)` waits against a `Fwd(Bool, Nat)`: the goal leaves such a family to what answers it, which has to agree with what the family is given. The function's own is none of them, being what is asked.
    within: Vec<Given>,
    /// The slot whose goal it is.
    why: WitnessOrigin,
}

/// A type a hole for a function over types is given by a conversion that waits: `List(Nat)`, for the `G` of `G(Nat)`.
struct Given {
    applied: Applied,
    /// What the hole stands applied to there.
    arguments: Vec<(Plicity, Term)>,
    /// The conversion's two sides, as it waits.
    sides: (Term, Term),
    /// The frames it waits on.
    frames: HeldFrames,
}

impl Given {
    /// Each type `metavar` is given, in the order the conversions that wait on it were parked.
    fn all(context: &mut Context, metavar: MetavarId) -> Result<Vec<Self>, Error> {
        let mut given = Vec::new();
        for (one, other, frames) in context.conversions_on(metavar) {
            let this = reduce_with(context, &one)?;
            let that = reduce_with(context, &other)?;
            for (hole, type_) in [(&this, &that), (&that, &this)] {
                let Subterm::Apply(apply) = &**hole else {
                    continue;
                };
                if !matches!(&*apply.head, Subterm::Metavar(found) if found.id == metavar) {
                    continue;
                }
                given.extend(Applied::of(type_).map(|applied| {
                    let arguments = apply
                        .arguments
                        .iter()
                        .map(|argument| (argument.plicity, argument.term.clone()))
                        .collect();

                    Self {
                        applied,
                        arguments,
                        sides: (one.clone(), other.clone()),
                        frames: frames.clone(),
                    }
                }));
            }
        }

        Ok(given)
    }

    /// Whether the conversion holds as what is solved so far has it, asked where it waits: `H(Nat)` is a `List(Nat)` in an arm that solves `H` to `List`, and is none outside it.
    fn hold(&self, context: &mut Context) -> Result<Probe, Error> {
        let (one, other) = &self.sides;

        context.standing_on(&self.frames, |context| commit_match(context, one, other))
    }

    /// Each type each of `families` is given.
    fn each(context: &mut Context, families: BTreeSet<MetavarId>) -> Result<Vec<Self>, Error> {
        let mut given = Vec::new();
        for family in families {
            given.extend(Self::all(context, family)?);
        }

        Ok(given)
    }
}

/// What the call around a goal gives the parts the goal leaves open: a function over types the type a conversion that waits gives it, `List(Nat)` for the `G` of `Hom(F, (X) => Option(G(X)))`, and a type the literals that wait for it, the `1` of `told([1])` for the `T` of `Named(List(T))`. It is what a dictionary in scope has to agree with to answer the goal ([`resolve_witness`](super::resolve_witness)), as it has to with the first where it states `F` ([`FunctionAsked`]).
#[derive(Default)]
pub struct PartsGiven {
    families: Vec<Given>,
    literals: Vec<ParkedChoice>,
}

impl PartsGiven {
    /// What the parts that `params`, a goal's, leave open are given.
    pub fn beneath(context: &mut Context, params: &[Term]) -> Result<Self, Error> {
        let mut open = BTreeSet::new();
        for param in params {
            let spelled = zonk_solved_term_metas(context, param);
            open.extend(context.unsolved_among(spelled.metavars()));
        }
        if open.is_empty() {
            return Ok(Self::default());
        }

        Ok(Self {
            literals: context.literals_on(&open),
            families: Given::each(context, open)?,
        })
    }

    /// Whether a dictionary of `type_` is told apart from `goal` by what they are given. One that would answer the goal were it not for them solves them to what the call then refuses, so nothing is lost by passing it over; one that cannot be told yet to agree is not told apart. What the question solves is undone.
    pub fn refuse(&self, context: &mut Context, type_: &Term, goal: &Term) -> Result<bool, Error> {
        if self.families.is_empty() && self.literals.is_empty() {
            return Ok(false);
        }
        let mark = context.solution_mark();
        let refused = self.refused(context, type_, goal);
        context.rollback_solutions(mark);
        context.end_solutions(mark);

        refused
    }

    /// [`Self::refuse`], with what it solves left standing: the families are held to the dictionary with the goal ([`held_whole`]), and each literal is then asked at the type that gives it.
    fn refused(&self, context: &mut Context, type_: &Term, goal: &Term) -> Result<bool, Error> {
        if matches!(held_whole(context, type_, goal, &self.families)?, Probe::No) {
            return Ok(true);
        }
        for literal in &self.literals {
            if !may_stand(context, literal)? {
                return Ok(true);
            }
        }

        Ok(false)
    }
}

/// Whether `literal` may stand at the type it waits at, as what is solved so far gives it, asked where it waits: `1` is no `A`, and may be one in an arm that shows `A` to be `Nat`. One whose type is open still may.
fn may_stand(context: &mut Context, literal: &ParkedChoice) -> Result<bool, Error> {
    context.standing_on(&literal.frames, |context| {
        let type_ = reduce_with(context, &literal.expected.type_)?;
        if stuck_on_metavar(context, &type_) {
            return Ok(true);
        }

        literal_may_be(context, &literal.written, &type_)
    })
}

/// The type formers the conversions that wait give `family`, `Fwd` for `?F(Bool, Nat)` against `Fwd(Bool, Nat)`: the term that awaits the two takes the family from it, and whichever argument the value is, the family applies that former. A variable's application is no such type, since nothing guesses at one.
fn formers_given(context: &mut Context, family: MetavarId) -> Result<BTreeSet<HeadKey>, Error> {
    Ok(Given::all(context, family)?
        .into_iter()
        .filter_map(|given| match given.applied.former {
            Former::Key(key) => Some(key),
            Former::Variable(_) => None,
        })
        .collect())
}

/// What the witnesses declared say of a goal ([`FunctionAsked::declared`]).
enum Declared {
    /// The parameters of the concept the witness declared at the goal's key is at.
    At(Vec<Term>),
    /// None is declared there, or the goal has no key, as none has over a variable.
    Nothing,
    /// The goal has no key yet, a parameter of it being open beneath its binder, and what gives that parameter may still be read ([`Sought::Guess`](crate::Sought::Guess)).
    Undecided,
}

impl FunctionAsked {
    /// The monad a `!` asks for of its region, and a report of an action. `None` where the registry names no `Monad` concept, in an embedding elaborating without the prelude.
    fn monad(context: &Context) -> Option<Self> {
        let concept = Global::Authored(context.syntax().monad.bind.concept.qualifier());
        context.concept(&concept)?;

        Some(Self {
            concept,
            functions: vec![0],
            goal: None,
        })
    }

    /// What `metavar` is asked to be: by each goal that waits on it, by each superclass what answers that goal holds, `Monad(?M)` for a `Monad/Lift(?M, N)` among them, and by the `!` reading its region's monad as it.
    ///
    /// **Two functions of one goal are read off one answer.** A goal with another parameter still open is asked where that one is a hole a waiting conversion gives a type ([`Given`]): `Hom(?F, ?G)`, for `F(?A)` given a `Back(Nat, Bool)` and `G(Nat)` given a `List(Nat)`, is answered at `Back` and `List`, which states both. Where nothing gives it one the goal is left out: resolution waits with it, since what would answer it moves with that parameter. A parameter open beneath its binder, `(X) => ?G(Bool, X)`, has no type of its own to be asked at, and leaves nothing out: the goal is asked, and what answers it is held to what `?G` is given as well.
    pub fn all(context: &mut Context, metavar: MetavarId) -> Result<Vec<Self>, Error> {
        let mut asked = Vec::new();
        if context.reads_monad(metavar) {
            asked.extend(Self::monad(context));
        }
        for (slot, goal, why) in context.witness_goals_on(metavar) {
            let goal = Reached {
                term: Term::hole(slot),
                type_: goal,
                premise: 0,
            };
            for application in applications(context, goal)? {
                let Some((concept, universes, params)) = as_concept_app(context, &application)
                else {
                    continue;
                };
                let mut functions = Vec::new();
                let mut others = Vec::new();
                for (position, param) in params.iter().enumerate() {
                    let param = reduce_with(context, param)?;
                    match &*param {
                        Subterm::Metavar(found) if found.id == metavar => functions.push(position),
                        _ => others.push((position, param)),
                    }
                }
                // A superclass over the goal's other function alone, `Monad(?N)` of a `Monad/Lift(?M, ?N)`, asks nothing of this one.
                if functions.is_empty() {
                    continue;
                }
                let mut beside = Vec::new();
                let mut families = BTreeSet::new();
                let mut open = false;
                for (position, param) in others {
                    match &*param {
                        Subterm::Metavar(found) => {
                            let given = Given::all(context, found.id)?;
                            open |= given.is_empty();
                            beside.extend(given.into_iter().map(|given| (position, given)));
                        }
                        _ => {
                            open |= flex_head(context, &param).is_some()
                                || stuck_on_metavar(context, &param);
                            families.extend(context.unsolved_among(param.metavars()));
                        }
                    }
                }
                if !open {
                    families.remove(&metavar);
                    let within = Given::each(context, families)?;
                    asked.push(Self {
                        concept,
                        functions,
                        goal: Some(Asking {
                            function: metavar,
                            universes,
                            params,
                            beside,
                            within,
                            why: why.clone(),
                        }),
                    });
                }
            }
        }

        Ok(asked)
    }

    /// The function at `values`, as each dictionary that answers the goal over `applied` states it, looked for in the order [`resolve_witness`](super::resolve_witness) looks: the premises in scope, the innermost that fits alone, then their superclasses, those that fit at the least depth, then the witness declared at the key. Empty where nothing answers, and `None` where whether one fits cannot be said yet, which nothing after it may answer for.
    fn answers(
        &self,
        context: &mut Context,
        applied: &Applied,
        values: &[(Plicity, Free)],
        arguments: &[(Plicity, Term)],
        parameters: Parameters,
    ) -> Result<Option<Vec<Term>>, Error> {
        let premises = context.witness_scope().cloned().collect::<Vec<_>>();
        let mut reached = premises
            .into_iter()
            .enumerate()
            .rev()
            .map(|(premise, (name, type_))| Reached {
                term: Term::free_var(&name),
                type_,
                premise,
            })
            .collect::<Vec<_>>();
        let mut direct = true;
        while !reached.is_empty() {
            let mut answers = Vec::new();
            for node in &reached {
                let type_ = reduce_with(context, &node.type_)?;
                let Some((concept, _, params)) = as_concept_app(context, &type_) else {
                    continue;
                };
                if concept != self.concept {
                    continue;
                }
                match self.fits(context, &type_, &params, applied, arguments)? {
                    Probe::Yes => answers.push(self.at_values(context, &params, values)?),
                    Probe::No => {}
                    Probe::Undecided => return Ok(None),
                }
                if direct && !answers.is_empty() {
                    break;
                }
            }
            if !answers.is_empty() {
                return Ok(Some(answers));
            }

            let mut beneath = Vec::new();
            for node in &reached {
                beneath.extend(superclass_projections(context, node)?);
            }
            reached = beneath;
            direct = false;
        }

        Ok(match self.declared(context, applied, parameters)? {
            Declared::At(params) => Some(vec![self.at_values(context, &params, values)?]),
            Declared::Nothing => Some(Vec::new()),
            Declared::Undecided => None,
        })
    }

    /// The function a dictionary of the concept at `params` is of, at `values`.
    fn at_values(
        &self,
        context: &mut Context,
        params: &[Term],
        values: &[(Plicity, Free)],
    ) -> Result<Term, Error> {
        let values = values
            .iter()
            .map(|(plicity, value)| (*plicity, Term::free_var(value)));

        reduce_with(
            context,
            &Term::apply_marked(params[self.functions[0]].clone(), values),
        )
    }

    /// Whether a dictionary of `type_`, the concept at `params`, answers the goal over `applied`: its function at `arguments` is that type, each function it has for a hole beside is the type that one is given, and the goal at its functions is `type_`, so what else stands beside them is the goal's too ([`Self::holds_whole`]). What the question solves is undone.
    ///
    /// **The holes are solved to its functions before the goal is held to it**, so a goal that names one again beneath a binder, `Hom(?F, (X) => ?F(List(X)))`, reads the dictionary's function there. Left open, `?F(List(X))` against that function's type would ask of `?F` what is being asked here, without end; and of two goals that hold each other's family, each question solves one hole more.
    fn fits(
        &self,
        context: &mut Context,
        type_: &Term,
        params: &[Term],
        applied: &Applied,
        arguments: &[(Plicity, Term)],
    ) -> Result<Probe, Error> {
        let mut pairs = self
            .functions
            .iter()
            .map(|at| {
                let read = Term::apply_marked(params[*at].clone(), arguments.to_vec());

                (read, applied.type_.clone())
            })
            .collect::<Vec<_>>();
        let goal = self
            .goal
            .as_ref()
            .filter(|goal| goal.params.len() > self.functions.len());
        if let Some(goal) = goal {
            let beside = goal.beside.iter().map(|(at, _)| at);
            for at in self.functions.iter().chain(beside) {
                pairs.push((params[*at].clone(), goal.params[*at].clone()));
            }
            for (at, given) in &goal.beside {
                let read = Term::apply_marked(params[*at].clone(), given.arguments.clone());
                pairs.push((read, given.applied.type_.clone()));
            }
        }

        let mark = context.solution_mark();
        let fits = all_convert(context, &pairs).and_then(|own| match (own, goal) {
            (Probe::No, _) => Ok(Probe::No),
            (own, None) => Ok(own),
            (own, Some(goal)) => self.holds_whole(context, goal, type_, own),
        });
        context.rollback_solutions(mark);
        context.end_solutions(mark);

        fits
    }

    /// Whether `goal`, whose holes came to `own` at the functions of the dictionary `type_`, is that type whole, and whether what its other families are given agrees ([`held_whole`]). What a family is given asks of it what is asked here of the function, so it is held only once the function is solved: a question inside another has one hole fewer to ask of.
    fn holds_whole(
        &self,
        context: &mut Context,
        goal: &Asking,
        type_: &Term,
        own: Probe,
    ) -> Result<Probe, Error> {
        let within: &[Given] = match own {
            Probe::Yes => &goal.within,
            Probe::No | Probe::Undecided => &[],
        };
        let params = goal.params.clone();
        let asked = Term::struct_type_at(self.concept, goal.universes.clone(), params);

        Ok(own.and(held_whole(context, type_, &asked, within)?))
    }

    /// What the witness declared at the goal's key says of it, the key read over `applied` and over the type each hole beside it is given.
    fn declared(
        &self,
        context: &mut Context,
        applied: &Applied,
        parameters: Parameters,
    ) -> Result<Declared, Error> {
        let Former::Key(key) = &applied.former else {
            return Ok(Declared::Nothing);
        };
        let mut heads = self
            .functions
            .iter()
            .map(|at| (*at, key.clone()))
            .collect::<BTreeMap<_, _>>();
        if let Some(goal) = &self.goal {
            for (at, given) in &goal.beside {
                let Former::Key(key) = &given.applied.former else {
                    return Ok(Declared::Nothing);
                };
                heads.insert(*at, key.clone());
            }
            for (position, param) in keyed(context, &self.concept, &goal.params) {
                if heads.contains_key(&position) {
                    continue;
                }
                let param = reduce_with(context, param)?;
                let head = match key_beneath(context, &param)? {
                    KeyedBy::Head(head) => head,
                    // The function itself stands there, as in `(X) => F(F(X))` beside `F`: whatever argument the value is, the function applies the type's own former.
                    KeyedBy::Open(Some(family)) if family == goal.function => key.clone(),
                    KeyedBy::Open(family) => {
                        let mut formers = match family {
                            Some(family) => formers_given(context, family)?,
                            None => BTreeSet::new(),
                        };
                        match formers.pop_first() {
                            Some(former) if formers.is_empty() => former,
                            _ if context.guesses() => return Ok(Declared::Nothing),
                            _ => return Ok(Declared::Undecided),
                        }
                    }
                    KeyedBy::Variable(_) | KeyedBy::Nothing => return Ok(Declared::Nothing),
                };
                heads.insert(position, head);
            }
        }
        let key = WitnessKey::from(heads.into_values());
        let why = self.goal.as_ref().map(|goal| &goal.why);
        let Some(witness) = context.witness(&self.concept, &key) else {
            if context.witness_unfinished(&self.concept, &key, why) {
                return Err(Error::Unfinished);
            }
            // One that was refused would have stated the function: nothing is guessed in its place.
            return match withheld_at(context, &self.concept, &key) {
                true => Err(Error::Poisoned),
                false => Ok(Declared::Nothing),
            };
        };

        Ok(Declared::At(match parameters {
            Parameters::Named => {
                let WitnessSignature { params, .. } =
                    read_witness_signature(context, &witness.signature)?;

                params
            }
            Parameters::Open => {
                let OpenedWitness { terminal, .. } = open_witness(context, &witness, None)?;
                let terminal = reduce_with(context, &terminal)?;
                let (_, _, params) = as_concept_app(context, &terminal)
                    .expect("a registered witness is declared at a concept");

                params
            }
        }))
    }
}

/// Whether `goal` is `type_`, a dictionary's, whole, and whether what the families `goal` leaves open are given, `within`, agrees with it.
///
/// **A dictionary answers where all the goal's holes are given holds together**, so one that would give one function at another's expense is passed over, and which argument is written first decides nothing. A type former is held ahead of the goal, since the term takes the family from it whatever answers here, and refuses there alone: it is held again behind the goal, which may be what gives the family, where nothing guesses at it. A variable's application is held behind it alone, since nothing but an answer gives a family that.
fn held_whole(
    context: &mut Context,
    type_: &Term,
    goal: &Term,
    within: &[Given],
) -> Result<Probe, Error> {
    let (variables, formers) = within
        .iter()
        .partition::<Vec<_>, _>(|given| given.applied.is_a_variables());
    for given in &formers {
        if matches!(given.hold(context)?, Probe::No) {
            return Ok(Probe::No);
        }
    }

    let mut held = commit_match(context, type_, goal)?;
    for given in formers.into_iter().chain(variables) {
        if matches!(held, Probe::No) {
            break;
        }
        held = held.and(given.hold(context)?);
    }

    Ok(held)
}

/// The guess a goal was refused for ([`guess_refused`]).
pub struct Guess {
    /// The function's place among the concept's parameters.
    position: usize,
    /// The implicit argument it was taken for.
    parameter: Symbol,
    /// A name whose type, written beside it, would have said the function ([`Guess::beside`]).
    bound: Option<Free>,
    /// The concept, where a superclass over the function alone would have said it and the reader may write one.
    concept: Option<Global>,
}

impl Guess {
    /// This guess with the first name in scope whose type holds what else `goal` left open, where there is one a type may be written beside: the name the call's own statement binds, since what the goal leaves open was born in that call. With a type written there the call has what the goal waited for.
    pub fn beside(self, context: &Context, goal: &Term) -> Self {
        let left = match &**goal {
            Subterm::StructType(StructType { params, .. }) => params
                .iter()
                .enumerate()
                .filter(|(at, _)| *at != self.position)
                .map(|(_, param)| param.metavars())
                .filter(|left| !left.is_empty())
                .collect::<Vec<_>>(),
            _ => Vec::new(),
        };
        if left.is_empty() {
            return self;
        }
        let bound = context
            .local_binders()
            .find(|(_, type_)| {
                let held = type_.metavars();
                left.iter().all(|left| !left.is_disjoint(&held))
            })
            .map(|(name, _)| *name)
            .filter(|name| name.nameable() && !context.bound_by_a_pattern(name));

        Self { bound, ..self }
    }

    /// This guess as the report of `goal`, the goal as it is shown, tells it.
    pub fn told(self, goal: &Term) -> Option<Box<Guessed>> {
        let Subterm::StructType(StructType { params, .. }) = &**goal else {
            return None;
        };

        Some(Box::new(Guessed {
            parameter: self.parameter,
            function: params.get(self.position)?.clone().into(),
            bound: self.bound,
            concept: self.concept,
        }))
    }
}

/// The guess that `goal`, the goal of `slot`, was refused for, asked where the goal stands: a function it names was guessed (`Solutions::is_guessed`), and a dictionary answers it at another (`answered_but_at`). `None` where no guess was made and where the goal misses for anything else, since saying the function would mend neither.
pub fn guess_refused(
    context: &mut Context,
    slot: MetavarId,
    goal: &Term,
) -> Result<Option<Guess>, Error> {
    let type_ = reduce_with(context, goal)?;
    let Some((concept, _, params)) = as_concept_app(context, &type_) else {
        return Ok(None);
    };
    // Read off the goal as it was written: reduced where no local stands, an argument is the solution it has, and nothing says that it was guessed.
    let Subterm::StructType(StructType {
        params: written, ..
    }) = &**goal
    else {
        return Ok(None);
    };
    let guessed = written
        .iter()
        .enumerate()
        .find_map(|(position, param)| match &**param {
            Subterm::Metavar(Metavar {
                id,
                origin:
                    MetavarOrigin::Implicit(ArgumentSite {
                        parameter: Some(parameter),
                        ..
                    }),
                ..
            }) if context.is_guessed(*id) => Some((position, *parameter)),
            _ => None,
        });
    let Some((position, parameter)) = guessed else {
        return Ok(None);
    };

    let mark = context.solution_mark();
    let answered = answered_but_at(context, &concept, &params, position);
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    if !answered? {
        return Ok(None);
    }

    // The goal itself stands first among its applications, its superclasses after it.
    let node = Reached {
        term: Term::hole(slot),
        type_,
        premise: 0,
    };
    let asked_alone = applications(context, node)?.iter().skip(1).any(|asked| {
        as_concept_app(context, asked).is_some_and(|(_, _, own)| {
            !own.is_empty() && own.iter().all(|own| *own == params[position])
        })
    });
    let declarable = context
        .island()
        .copied()
        .is_some_and(|module| may_declare(context, &module, &concept, &[]));

    Ok(Some(Guess {
        position,
        parameter,
        bound: None,
        concept: (declarable && !asked_alone).then_some(concept),
    }))
}

/// Whether a dictionary answers `concept` at `params` but for the function at `position`: a premise in scope, a superclass of one, or the witness declared at the key. What it solves is the caller's to undo.
fn answered_but_at(
    context: &mut Context,
    concept: &Global,
    params: &[Term],
    position: usize,
) -> Result<bool, Error> {
    let premises = context.witness_scope().cloned().collect::<Vec<_>>();
    let premise = premise_where(context, &premises, |context, type_| {
        answers_but_at(context, type_, concept, params, position)
    })?;
    if premise.is_some() {
        return Ok(true);
    }

    let mut heads = Vec::with_capacity(params.len());
    for (_, param) in keyed(context, concept, params) {
        let param = reduce_with(context, param)?;
        let KeyedBy::Head(head) = key_beneath(context, &param)? else {
            return Ok(false);
        };
        heads.push(head);
    }
    let Some(witness) = context.witness(concept, &WitnessKey::from(heads)) else {
        return Ok(false);
    };
    let OpenedWitness { terminal, .. } = open_witness(context, &witness, None)?;

    answers_but_at(context, &terminal, concept, params, position)
}

/// Whether a dictionary of `type_` is one of `concept` at each of `params` but the function at `position`, and there at another function of the same former: `(A) => Back(A, S)` for the `(S) => Back(Nat, S)` guessed.
fn answers_but_at(
    context: &mut Context,
    type_: &Term,
    concept: &Global,
    params: &[Term],
    position: usize,
) -> Result<bool, Error> {
    let type_ = reduce_with(context, type_)?;
    let Some((stated, _, own)) = as_concept_app(context, &type_) else {
        return Ok(false);
    };
    if stated != *concept {
        return Ok(false);
    }
    let mut formers = Vec::with_capacity(2);
    for function in [&own[position], &params[position]] {
        let function = reduce_with(context, function)?;
        let KeyedBy::Head(former) = key_beneath(context, &function)? else {
            return Ok(false);
        };
        formers.push(former);
    }
    if formers[0] != formers[1] {
        return Ok(false);
    }

    let beside = own
        .iter()
        .cloned()
        .zip(params.iter().cloned())
        .enumerate()
        .filter(|(at, _)| *at != position)
        .map(|(_, pair)| pair)
        .collect::<Vec<_>>();
    let mark = context.solution_mark();
    let answers = all_convert(context, &beside).and_then(|held| {
        Ok(matches!(held, Probe::Yes)
            && matches!(
                commit_match(context, &own[position], &params[position])?,
                Probe::No
            ))
    });
    context.rollback_solutions(mark);
    context.end_solutions(mark);

    answers
}

/// Whether each of `pairs` converts, held together: what one solves the next is asked under. Undecided where one is and none is apart.
fn all_convert(context: &mut Context, pairs: &[(Term, Term)]) -> Result<Probe, Error> {
    let mut held = Probe::Yes;
    for (own, asked) in pairs {
        match commit_match(context, own, asked)? {
            Probe::Yes => {}
            Probe::No => return Ok(Probe::No),
            Probe::Undecided => held = Probe::Undecided,
        }
    }

    Ok(held)
}

/// The type of the dictionary `node`, reduced, and that of each superclass it holds, at every depth, nearest first.
fn applications(context: &mut Context, node: Reached) -> Result<Vec<Term>, Error> {
    let mut found = Vec::new();
    let mut frontier = VecDeque::from([node]);
    while let Some(node) = frontier.pop_front() {
        found.push(reduce_with(context, &node.type_)?);
        frontier.extend(superclass_projections(context, &node)?);
    }

    Ok(found)
}

/// What the goals of a function over types say of it against a type ([`function_stated`]).
pub enum Stated {
    /// What the function holds at each argument of the type: the argument as the function has it, over its values, where one stands in it, and `None` where the function takes the type's own.
    Places(Vec<Option<Term>>),
    /// Nothing answers a goal of it, or none asks.
    Nothing,
    /// Two goals are answered at two functions, or one at a function of another shape, or whether something answers one cannot be said yet.
    Apart,
}

/// What `asked`, the goals of one function over types, say of it against `applied`, the type it is at `arguments`, `values` standing for those in what is answered.
///
/// Read with nothing minted where a value stands bare wherever it stands, which is every witness at a former's own arguments. One that stands inside an argument, `A` in `Box({W, A})`, is read again with the witness's parameters as metavariables, which stand in what is answered. The caller holds the transaction: what is minted here goes with a function it does not commit.
pub fn function_stated(
    context: &mut Context,
    asked: &[FunctionAsked],
    applied: &Applied,
    values: &[(Plicity, Free)],
    arguments: &[(Plicity, Term)],
) -> Result<Stated, Error> {
    let Some(named) = bodies(
        context,
        asked,
        applied,
        values,
        arguments,
        Parameters::Named,
    )?
    else {
        return Ok(Stated::Apart);
    };
    let Some(read) = named
        .iter()
        .map(|body| applied.places(body, values))
        .collect::<Option<Vec<_>>>()
    else {
        return Ok(Stated::Apart);
    };
    let Some(first) = read.first() else {
        return Ok(Stated::Nothing);
    };
    if read.iter().all(|places| bare(places, values)) {
        return Ok(match read.iter().all(|places| places == first) {
            true => Stated::Places(first.clone()),
            false => Stated::Apart,
        });
    }

    let Some(opened) = bodies(context, asked, applied, values, arguments, Parameters::Open)? else {
        return Ok(Stated::Apart);
    };
    let (first, others) = opened
        .split_first()
        .expect("what answered with its parameters named answers with them open");
    for other in others {
        if !matches!(commit_match(context, first, other)?, Probe::Yes) {
            return Ok(Stated::Apart);
        }
    }
    let first = zonk_solved_term_metas(context, first);

    Ok(applied
        .places(&first, values)
        .map_or(Stated::Apart, Stated::Places))
}

/// The body each of `asked` is answered at, in the order they are asked. `None` where one of them cannot be said yet ([`FunctionAsked::answers`]).
fn bodies(
    context: &mut Context,
    asked: &[FunctionAsked],
    applied: &Applied,
    values: &[(Plicity, Free)],
    arguments: &[(Plicity, Term)],
    parameters: Parameters,
) -> Result<Option<Vec<Term>>, Error> {
    let mut bodies = Vec::new();
    for asked in asked {
        let Some(answers) = asked.answers(context, applied, values, arguments, parameters)? else {
            return Ok(None);
        };
        bodies.extend(answers);
    }

    Ok(Some(bodies))
}

/// The places `values` stand at where nothing states the function: a type's last arguments, of which there are `arguments`, the partial application a curried family has. `None` where the values are more than those.
pub fn last_arguments(arguments: usize, values: &[(Plicity, Free)]) -> Option<Vec<Option<Term>>> {
    let kept = arguments.checked_sub(values.len())?;

    Some(
        iter::repeat_n(None, kept)
            .chain(values.iter().map(|(_, value)| Some(Term::free_var(value))))
            .collect(),
    )
}

/// `type_`, weak-head normal, read as a monad applied to a value: the monad, as the function of its value a bind is handed, its binder at `sort`. `None` for a type that is no former or variable applied, as `Nat` is none, for one whose head is still open, and for one that is no value of the monad its former has a witness at.
///
/// **Which argument is the value is the witness's to say** ([`function_stated`]): `State(S, Nat)` is `(A) => State(S, A)` at `Nat`, and `Back(Nat, S)` is `(A) => Back(A, S)` where the `Monad` witness of `Back` is declared at that. Where none stands, the last argument is taken, and whether what is read *is* a monad is witness resolution's answer.
///
/// **It reads a region whose value is still unsolved**, which is not a region with no monad. A lambda handed to a parameter at `(Nat) -> Try(Io/Error, A)`, `A` the caller's implicit, has the region `Try(Io/Error, ?)`: only the value the `!` itself will solve is open. Conversion, which `region_monad` asks, leaves both the abstracted slot and the argument flexible and declines, and the region is read here instead, so annotating the enclosing type changes nothing.
pub fn monad_of(context: &mut Context, type_: &Term, sort: &Term) -> Result<Option<Term>, Error> {
    let mark = context.solution_mark();
    let read = read_monad(context, type_, sort);
    if !matches!(read, Ok(Some(_))) {
        context.rollback_solutions(mark);
    }
    context.end_solutions(mark);

    read
}

/// [`monad_of`] inside its transaction.
fn read_monad(context: &mut Context, type_: &Term, sort: &Term) -> Result<Option<Term>, Error> {
    let Some(applied) = Applied::of(type_) else {
        return Ok(None);
    };
    let binder = context.fresh(None);
    let values = [(Plicity::Explicit, binder)];
    let value = context.fresh_hole_metavar(sort.clone(), None);
    let arguments = [(Plicity::Explicit, value.clone())];
    let asked = FunctionAsked::monad(context);
    let places = match function_stated(context, asked.as_slice(), &applied, &values, &arguments)? {
        Stated::Places(places) => Some(places),
        Stated::Nothing => last_arguments(applied.arguments.len(), &values),
        Stated::Apart => None,
    };
    let Some(places) = places else {
        return Ok(None);
    };

    // A value that stands bare at one argument is that argument, so the monad at it is the type by construction. Anywhere else the type is held to what the witness states.
    let decided = bare(&places, &values) && places.iter().flatten().count() == 1;
    let arguments = applied
        .arguments
        .iter()
        .zip(places)
        .map(|(kept, place)| place.unwrap_or_else(|| kept.clone()))
        .collect();
    let monad = Term::func_marked(
        [(Plicity::Explicit, binder, sort.clone())],
        applied.at(None, arguments),
    );
    if decided {
        return Ok(Some(monad));
    }

    Ok(
        match commit_match(context, &Term::apply(monad.clone(), [value]), type_)? {
            Probe::Yes => Some(zonk_solved_term_metas(context, &monad)),
            Probe::No | Probe::Undecided => None,
        },
    )
}
