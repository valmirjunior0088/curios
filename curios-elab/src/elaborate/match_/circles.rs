//! Whether a variable an arm would solve leads back to itself by way of a call held to its case.
//!
//! The certifier solves a variable wherever its value does not name it, and asks nothing of what the arms around hold: an equation between two terms of a run that reaches the arm is true of them whatever else is. But a reader of the arm meets the case of a scrutinee in its place, so of `k := p(g(y))` where an arm around holds `g(y)` to `k + 1` each reading of `k` leads to the next, until the budget ends it. So elaboration asks first, and leaves such an equation standing: a match on it is written as a function of its right side, whose own variable the case solves in its place ([`Convoy::left_standing`](super::convoy::Convoy::left_standing)), and a step is not taken.
//!
//! **What is missed here costs the budget, and never the truth**, the certifier reading the match that is written as it reads any other. So both questions read names and reduce nothing.

use {
    crate::{Context, children, zonk_solved_term_metas},
    curios_core::{Apply, Free, Global, Mention, Proj, Subterm, Telescope, Term, project_literal},
    curios_rules::reached,
    std::{cell::OnceCell, collections::BTreeSet},
};

/// Whether `value` put for `name` may lead back to `name`, by names: it names one of the locals a scrutinee does whose case leads there. Asked of a match somebody wrote, whose equation stands beside its arm where nothing is solved of it, for a proof to read. A scrutinee that names no local, as `spin(3)`, is passed over: the equation is one its author asks to have solved, and a circle by way of it costs nothing until the arm reads round it.
pub fn may_lead_back(context: &Context, name: &Free, value: &Term) -> bool {
    let in_force = InForce::with(context, None);
    let mut read = Read::default();
    read.term(&in_force, value);
    while let Some(held) = in_force
        .held
        .iter()
        .position(|held| !read.cases.contains(&held.place) && held.names_one_of(&read.locals))
    {
        read.case_of(&in_force, held);
    }

    read.locals.contains(name)
}

/// Whether `value` put for `name` leads back to `name`: the certifier would not solve it so ([`reached`]), or a scrutinee held to its case would then read itself by way of it.
///
/// Asked of a step, which nobody wrote and nothing stands beside, so it is finer than [`may_lead_back`]: **a scrutinee is read where one of its locals is, and what it comes to a call of is called** ([`Calls`]). `put(b, s)` names `s` and never `run`, so nothing it comes to is `run(s)`, and the payload of `match run(s) | clo(_, _, body) => body end` at `Val(arrow(put(a, s), put(b, s)))` is a `Val(put(b, s))`. The call's other locals are not asked for, since reduction can drop one.
///
/// The circle need not pass by a scrutinee `value` reads first: with `up(k)` held to `p + 1` and `p` solved to `pred(up(pred(j)))`, `j` put for `k + 1` makes `p` the `p` it was. One that stood before, and that `value` has no part in, is not laid to it.
pub fn leads_back(context: &Context, name: &Free, value: &Term) -> bool {
    let in_force = InForce::with(context, Some((*name, value.clone())));
    let mut of_value = Read::default();
    of_value.term(&in_force, value);

    reached(context, &in_force.solved, value, name)
        || (0..in_force.held.len()).any(|place| {
            let mut read = Read::default();
            read.case_of(&in_force, place);
            read.every_scrutinee(&in_force);
            if !read.is_told_by(&in_force, name) {
                return false;
            }
            // Of what the case comes to read, what `value` brings to it: a local of its own, and a call of either's.
            let mut brought = Read {
                locals: of_value.locals.clone(),
                ..Read::default()
            };
            while let Some(next) = in_force.held.iter().position(|held| {
                !brought.cases.contains(&held.place)
                    && held.may_be_called_by(&brought.locals)
                    && read.calls(context, held.calls(&in_force))
            }) {
                if next == place {
                    return true;
                }
                brought.case_of(&in_force, next);
            }

            false
        })
}

/// Whether some scrutinee held to its case names `name`, or has a case that leads to it: where none does, nothing put for it leads back by way of one.
pub fn may_be_led_back_to(context: &Context, name: &Free) -> bool {
    let in_force = InForce::with(context, None);

    in_force.held.iter().any(|held| {
        let mut read = Read::default();
        read.term(&in_force, &held.case);

        held.locals.contains(name) || read.locals.contains(name)
    })
}

/// What the arms around hold, as a reader in them meets it.
struct InForce<'c, 'l> {
    context: &'c Context<'l>,
    /// Each variable solved, with its value.
    solved: Vec<(Free, Term)>,
    held: Vec<Held>,
}

/// A scrutinee held to its case.
struct Held {
    place: usize,
    scrutinee: Term,
    case: Term,
    /// The locals it names, closed under what they stand for.
    locals: BTreeSet<Free>,
    calls: OnceCell<Calls>,
}

impl<'c, 'l> InForce<'c, 'l> {
    /// What is in force, with `solution` beside it where one is asked of.
    ///
    /// Its solved metavariables are materialized: one stands over every local in scope where it was born, and would be read as naming them all.
    fn with(context: &'c Context<'l>, solution: Option<(Free, Term)>) -> Self {
        let (mut solved, mut held) = (Vec::from_iter(solution), Vec::new());
        for (refined, value) in context.in_force_refinements() {
            let [refined, value] =
                [refined, value].map(|term| zonk_solved_term_metas(context, &term));
            match &*refined {
                Subterm::Var(var) if let Some(name) = var.as_free() => solved.push((*name, value)),
                _ => held.push((refined, value)),
            }
        }
        let mut in_force = Self {
            context,
            solved,
            held: Vec::new(),
        };
        in_force.held = held
            .into_iter()
            .enumerate()
            .map(|(place, (scrutinee, case))| {
                let mut read = Read::default();
                read.term(&in_force, &scrutinee);

                Held {
                    place,
                    scrutinee,
                    case,
                    locals: read.locals,
                    calls: OnceCell::new(),
                }
            })
            .collect();

        in_force
    }

    /// What `local` stands for: its definition, and what it is solved to.
    fn stands_for(&self, local: &Free) -> impl Iterator<Item = &Term> {
        let solved = self
            .solved
            .iter()
            .filter(move |(name, _)| name == local)
            .map(|(_, value)| value);

        solved.chain(self.context.definition_body(local))
    }

    /// Whether `local` is a number, a word or a truth value, which nothing is a call of.
    fn is_data(&self, local: &Free) -> bool {
        let mut type_ = self.context.assumption(local);
        while let Some(Subterm::Instance(instance)) = type_.map(|type_| &**type_) {
            type_ = self.context.declaration_body(&instance.name);
        }

        type_.is_some_and(|type_| matches!(&**type_, Subterm::Intrinsic(_)))
    }

    /// What the field `term` reads is, where what it is read off stands for a literal.
    fn part(&self, term: &Term) -> Option<Term> {
        let Subterm::Proj(Proj { head, field }) = &**term else {
            return None;
        };
        let mut head = self.part(head).unwrap_or_else(|| head.clone());
        loop {
            let standing = match &*head {
                Subterm::Var(var) => var
                    .as_free()
                    .and_then(|local| self.stands_for(local).next().cloned()),
                _ => None,
            };
            match standing {
                Some(standing) => head = standing,
                None => return project_literal(field, head).ok(),
            }
        }
    }
}

impl Held {
    fn names_one_of(&self, locals: &BTreeSet<Free>) -> bool {
        !self.locals.is_disjoint(locals)
    }

    /// Whether a reader of `locals` may come to a call of it: it names one of them, or none at all, as `spin(3)` does, which any reader may call.
    fn may_be_called_by(&self, locals: &BTreeSet<Free>) -> bool {
        self.locals.is_empty() || self.names_one_of(locals)
    }

    fn calls(&self, in_force: &InForce) -> &Calls {
        self.calls
            .get_or_init(|| Calls::of(in_force, &self.scrutinee))
    }
}

/// What a reader comes to: the locals, closed under what they stand for, and the terms they were met in.
#[derive(Default)]
struct Read {
    locals: BTreeSet<Free>,
    terms: Vec<Term>,
    /// The scrutinees whose cases were read.
    cases: BTreeSet<usize>,
    /// The declarations those terms name, closed under their bodies, and how many of the terms were asked.
    declarations: BTreeSet<Global>,
    asked: usize,
}

impl Read {
    fn term(&mut self, in_force: &InForce, term: &Term) {
        let mut pending = vec![term.clone()];
        while let Some(term) = pending.pop() {
            for local in term.mentions().locals() {
                if self.locals.insert(*local) {
                    pending.extend(in_force.stands_for(local).cloned());
                }
            }
            self.terms.push(term);
        }
    }

    fn case_of(&mut self, in_force: &InForce, place: usize) {
        self.cases.insert(place);
        self.term(in_force, &in_force.held[place].case);
    }

    /// Every scrutinee met from what is read already, its case read in its turn.
    fn every_scrutinee(&mut self, in_force: &InForce) {
        while let Some(next) = in_force.held.iter().position(|held| {
            !self.cases.contains(&held.place)
                && held.may_be_called_by(&self.locals)
                && self.calls(in_force.context, held.calls(in_force))
        }) {
            self.case_of(in_force, next);
        }
    }

    /// Whether what `name` stands for is any part of what is read: it is met, or names a scrutinee whose case was.
    fn is_told_by(&self, in_force: &InForce, name: &Free) -> bool {
        let of_a_scrutinee = |place: &usize| in_force.held[*place].locals.contains(name);

        self.locals.contains(name) || self.cases.iter().any(of_a_scrutinee)
    }

    /// Whether one of `calls` is named by what is read, or by a definition that names, however far down.
    fn calls(&mut self, context: &Context, calls: &Calls) -> bool {
        if calls.any || !calls.locals.is_disjoint(&self.locals) {
            return true;
        }
        if calls.declarations.is_empty() {
            return false;
        }
        while let Some(term) = self.terms.get(self.asked).cloned() {
            self.asked += 1;
            for name in term.mentions().declarations() {
                if self.declarations.insert(*name) {
                    self.terms.extend(context.declaration_body(name).cloned());
                }
            }
        }

        !calls.declarations.is_disjoint(&self.declarations)
    }
}

/// What a scrutinee may come to a call of, so that a reader who calls none of them never meets it: what it calls, and what the definitions of those answer with a call of, `g` for `both(y, g).0` where `both` answers `(g(y), 0)`.
///
/// A definition is read at what it is made at, so `mk(k, w, n)` that answers `w(n)` comes to a call of `w` and of none of the rest. **A part of what a match in it is on may be any of them**, and then each function it is made at counts, and each call. A function inside a value it takes apart is missed, and one it hands itself in another's place.
#[derive(Default)]
struct Calls {
    locals: BTreeSet<Free>,
    declarations: BTreeSet<Global>,
    /// Whether it may be any, a metavariable standing in its place.
    any: bool,
}

impl Calls {
    fn of(in_force: &InForce, scrutinee: &Term) -> Self {
        let mut calls = Self::default();
        if calls.answered(in_force, scrutinee, &mut BTreeSet::new()) {
            for mention in &scrutinee.mentions() {
                match mention {
                    Mention::Local(local) => {
                        if !in_force.is_data(local) {
                            calls.locals.insert(*local);
                        }
                    }
                    Mention::Declaration(name) => calls.call_of(in_force, name),
                }
            }
        }

        calls
    }

    /// Add `name`, unless it comes to an operation of the language's own ([`is_operation`]).
    fn call_of(&mut self, in_force: &InForce, name: &Global) {
        let is_operation = in_force
            .context
            .declaration_body(name)
            .is_some_and(|body| is_operation(in_force.context, body, &mut BTreeSet::from([*name])));
        if !is_operation {
            self.declarations.insert(*name);
        }
    }

    /// Add what `term` answers with a call of, the definitions `opened` read already. Answers whether that may be something handed to a definition, or a part of what a match is on.
    fn answered(&mut self, in_force: &InForce, term: &Term, opened: &mut BTreeSet<Global>) -> bool {
        match &**term {
            Subterm::Var(var) => {
                let Some(local) = var.as_free() else {
                    return true;
                };
                let standing = in_force.stands_for(local).cloned().collect::<Vec<_>>();
                if standing.is_empty() {
                    self.locals.insert(*local);
                }

                self.any_answered(in_force, standing, opened)
            }
            Subterm::Instance(instance) => {
                self.call_of(in_force, &instance.name);
                let body = match opened.insert(instance.name) {
                    true => in_force.context.declaration_body(&instance.name).cloned(),
                    false => None,
                };

                self.any_answered(in_force, body, opened)
            }
            Subterm::Apply(Apply { head, .. }) => match self.made(in_force, term, opened) {
                Some(body) => self.answered(in_force, &body, opened),
                None => self.answered(in_force, head, opened),
            },
            Subterm::Proj(Proj { head, .. }) => {
                let read = in_force.part(term).unwrap_or_else(|| head.clone());

                self.answered(in_force, &read, opened)
            }
            Subterm::Func(func) => self.answered(in_force, func.telescope.terminal(), opened),
            // What it is on is answered with only where an arm hands on a part of that.
            Subterm::Match(matched) => {
                let arms = children(term)
                    .into_iter()
                    .filter(|part| ![&matched.head, &matched.goal].contains(&part));
                let handed = self.any_answered(in_force, arms, opened);
                if handed {
                    let mut calls = Self::default();
                    calls.answered(in_force, &matched.head, opened);
                    self.any |= calls.any;
                    self.locals.extend(
                        calls
                            .locals
                            .into_iter()
                            .filter(|local| !in_force.is_data(local)),
                    );
                    self.declarations.extend(calls.declarations);
                }

                handed
            }
            Subterm::Let(_) | Subterm::Tuple(_) | Subterm::Struct(_) | Subterm::Intrinsic(_) => {
                self.any_answered(in_force, children(term), opened)
            }
            Subterm::Metavar(_) => {
                self.any = true;

                false
            }
            // A constructor's value and a type are no call, whatever is in them.
            Subterm::Variant(_)
            | Subterm::Sort(_)
            | Subterm::FuncType(_)
            | Subterm::TupleType(_)
            | Subterm::InductType(_)
            | Subterm::StructType(_) => false,
        }
    }

    /// The body of the definition `call` is of, at what it is made at, where no call of it was read already.
    fn made(
        &mut self,
        in_force: &InForce,
        call: &Term,
        opened: &mut BTreeSet<Global>,
    ) -> Option<Term> {
        let Subterm::Apply(Apply { head, arguments }) = &**call else {
            return None;
        };
        let Subterm::Instance(instance) = &**head else {
            return None;
        };
        let Subterm::Func(func) = &**in_force.context.declaration_body(&instance.name)? else {
            return None;
        };
        if func.telescope.len() != arguments.len() || !opened.insert(instance.name) {
            return None;
        }
        self.call_of(in_force, &instance.name);
        let arguments = arguments
            .iter()
            .map(|argument| argument.term.clone())
            .collect::<Vec<_>>();

        match func.telescope.clone().open_params(&arguments) {
            Telescope::Done(body) => Some(*body),
            Telescope::Cons(..) => None,
        }
    }

    /// [`Calls::answered`] of every one of `terms`, each read whatever another answers.
    fn any_answered(
        &mut self,
        in_force: &InForce,
        terms: impl IntoIterator<Item = Term>,
        opened: &mut BTreeSet<Global>,
    ) -> bool {
        let mut handed = false;
        for term in terms {
            handed |= self.answered(in_force, &term, opened);
        }

        handed
    }
}

/// Whether `term` comes to an operation of the language's own, as `/std/Nat/add` does and the witness `a + b` is read through, the definitions `met` read already.
///
/// **No scrutinee is met by such a name.** What it comes to is the operation over what it is handed, whose own calls are counted; and every reader that adds names what every other does, so any two recursions that count would lead to one another.
fn is_operation(context: &Context, term: &Term, met: &mut BTreeSet<Global>) -> bool {
    match &**term {
        Subterm::Intrinsic(_) => true,
        Subterm::Instance(instance) => {
            met.insert(instance.name)
                && context
                    .declaration_body(&instance.name)
                    .is_some_and(|body| is_operation(context, body, met))
        }
        Subterm::Func(func) => is_operation(context, func.telescope.terminal(), met),
        Subterm::Apply(Apply { head, .. }) | Subterm::Proj(Proj { head, .. }) => {
            is_operation(context, head, met)
        }
        Subterm::Struct(structure) => structure
            .fields
            .iter()
            .all(|field| is_operation(context, field, met)),
        Subterm::Var(_)
        | Subterm::Match(_)
        | Subterm::Let(_)
        | Subterm::Tuple(_)
        | Subterm::Variant(_)
        | Subterm::Metavar(_)
        | Subterm::Sort(_)
        | Subterm::FuncType(_)
        | Subterm::TupleType(_)
        | Subterm::InductType(_)
        | Subterm::StructType(_) => false,
    }
}
