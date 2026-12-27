//! What function over types a witness is declared at, read against a type: which arguments of the type the function's value stands at, and how.
//!
//! **The witness says it.** `satisfy (@S: Type) -> Monad((A: Type) => Back(A, S))` states that a `Back` is a monad in its first argument, and a hole a `Monad` goal waits on is solved to that function where it meets a `Back`. A family's last arguments are taken for the value only where no goal asks what the function is, or no witness answers one.

use {
    super::{
        KeyedBy, OpenedWitness, Probe, Reached, WitnessSignature, as_concept_app, commit_match,
        flex_head, key_beneath, keyed, open_witness, read_witness_signature,
        superclass_projections,
    },
    crate::{Context, Error, reduce_with, stuck_on_metavar, zonk_solved_term_metas},
    curios_common::Plicity,
    curios_core::{
        Apply, Build, Free, Global, HeadKey, InductType, Intrinsic, MetavarId, StructType, Subterm,
        Term, Universes, WitnessKey, WitnessOrigin,
    },
    std::{
        collections::{BTreeMap, VecDeque},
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
    universes: Universes,
    params: Vec<Term>,
    /// The slot whose goal it is.
    why: WitnessOrigin,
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
    /// A goal with another parameter still open is left out: resolution waits with it, since what would answer it moves with that parameter.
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
                let mut open = false;
                for (position, param) in params.iter().enumerate() {
                    let param = reduce_with(context, param)?;
                    match &*param {
                        Subterm::Metavar(found) if found.id == metavar => functions.push(position),
                        _ => {
                            open |= flex_head(context, &param) || stuck_on_metavar(context, &param)
                        }
                    }
                }
                if !functions.is_empty() && !open {
                    asked.push(Self {
                        concept,
                        functions,
                        goal: Some(Asking {
                            universes,
                            params,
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

        let params = self.declared(context, applied, parameters)?;
        let answer = params
            .map(|params| self.at_values(context, &params, values))
            .transpose()?;

        Ok(Some(answer.into_iter().collect()))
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

    /// Whether a dictionary of `type_`, the concept at `params`, answers the goal over `applied`: its function at `arguments` is that type, and the goal at its function is `type_`, so what stands beside the function is the goal's too. What the question solves is undone.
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
        if let Some(goal) = &self.goal
            && goal.params.len() > self.functions.len()
        {
            let mut asked = goal.params.clone();
            for at in &self.functions {
                asked[*at] = params[*at].clone();
            }
            let asked = Term::struct_type_at(self.concept, goal.universes.clone(), asked);
            pairs.push((type_.clone(), asked));
        }

        let mark = context.solution_mark();
        let fits = all_convert(context, &pairs);
        context.rollback_solutions(mark);
        context.end_solutions(mark);

        fits
    }

    /// The parameters of the concept the witness declared at the goal's key over `applied` is at. `None` where none is declared there, and where the goal has no key, as none has over a variable.
    fn declared(
        &self,
        context: &mut Context,
        applied: &Applied,
        parameters: Parameters,
    ) -> Result<Option<Vec<Term>>, Error> {
        let Former::Key(key) = &applied.former else {
            return Ok(None);
        };
        let mut heads = self
            .functions
            .iter()
            .map(|at| (*at, key.clone()))
            .collect::<BTreeMap<_, _>>();
        if let Some(goal) = &self.goal {
            for (position, param) in keyed(context, &self.concept, &goal.params) {
                if heads.contains_key(&position) {
                    continue;
                }
                let param = reduce_with(context, param)?;
                let KeyedBy::Head(head) = key_beneath(context, &param)? else {
                    return Ok(None);
                };
                heads.insert(position, head);
            }
        }
        let key = WitnessKey::from(heads.into_values());
        let why = self.goal.as_ref().map(|goal| &goal.why);
        let Some(witness) = context.witness(&self.concept, &key) else {
            return match context.witness_unfinished(&self.concept, &key, why) {
                true => Err(Error::Unfinished),
                false => Ok(None),
            };
        };

        Ok(Some(match parameters {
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
