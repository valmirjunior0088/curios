//! Whether a type has a value, shown by one: what a recursion not shown to end answers must have a value, so what a proof concludes of the recursion holds of a function that returns (`documentation/design/soundness/totality-of-the-erased-program.md`).
//!
//! **What is built is judged, never trusted.** Each candidate is typed by [`check`] at the type it is built for, in a search whose records are all taken back as it ends ([`Certifier::aside`]), so a value found here is one the certifier's own typing accepts, and a slip in building refuses and admits nothing.
//!
//! **One fact is taken without a term**: a carrier of an effect has a value at every type — `Io`, a box, a latch, a handle — as `documentation/design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md` states. Each is a local assumed for the span of the search, at a function over the parameters opened around it applied to them, so a value built under those parameters is a term of the scope the search began in once they close.
//!
//! **An argument is read off the type asked.** Where what a constructor targets or a given function answers names one of its parameters, the argument is what stands at the same place in the type asked, read part for part through an application of as many arguments, a family or a structure of the same name and an intrinsic of the same kind, each forced at its head alone and no binder entered; a parameter it names nowhere is built. An argument read is typed at its parameter like any other, and one refused there gives no value, so a reading that goes wrong refuses.
//!
//! **A value is made of no member of a group being checked.** An inner recursion answering one in its place may call back the group around it, whose descent was shown with that recursion folded, and that group no longer descends once the recursion is read as the value it answers. So the scope gives none, and an argument read off a type that names one gives no value. A type a value carries may name one, a parameter's, a list's element or what a family or a structure is given: nothing a value does runs it. A member's folded selection, which a reduct spells it by, names no local and is typed as the group it is, its own recursions asked for values of their own, and one that needs itself is refused ([`Certifier::typing_once`]).

#[cfg(test)]
mod tests;

use {
    super::{Certifier, Error, check, infer},
    curios_analysis::Driver,
    curios_common::{Plicity, recurse},
    curios_core::{
        Advance, Bound, Build, Entry, Free, FuncType, Global, InductDecl, InductType, Intrinsic,
        Nat, Probe, Subterm, Telescope, Term, TupleType,
    },
    curios_num::{Binary, Floating},
    std::{iter, mem, slice},
};

/// A value of `type_` the certifier's typing accepts in the scope as it stands, or `None` where none is built: from the type's formers, from what the scope's locals give but the members of a group being checked, and from the effects' carriers.
pub fn witness(certifier: &mut Certifier, type_: &Term) -> Result<Option<Term>, Error> {
    certifier.aside(|certifier| {
        let checked = certifier.members_being_checked();
        let givens = certifier
            .local_names()
            .into_iter()
            .filter(|name| !checked.contains(name))
            .map(|name| Term::free_var(&name))
            .collect();
        Building {
            certifier,
            checked,
            givens,
            opened: Vec::new(),
            stated: Vec::new(),
            entered: Vec::new(),
            applying: Vec::new(),
        }
        .value(type_)
    })
}

struct Building<'c, 'a> {
    certifier: &'c mut Certifier<'a>,
    /// The members of the groups being checked, which no value is made of.
    checked: Vec<Free>,
    /// The locals a value may be made of, innermost last.
    givens: Vec<Term>,
    /// The parameters of the functions being built, outermost first.
    opened: Vec<(Plicity, Free, Term)>,
    /// Each carrier of an effect stated, as the local standing for it and its type.
    stated: Vec<(Free, Term)>,
    /// The families and structures being built, each by its name and the instance asked, forced at its head, entered where [`enters`] lets it be.
    entered: Vec<(Global, Term)>,
    /// The givens being applied, each set aside while the arguments it is applied to are built.
    applying: Vec<Term>,
}

impl Building<'_, '_> {
    fn value(&mut self, type_: &Term) -> Result<Option<Term>, Error> {
        recurse(|| {
            let Some(forced) = self.certifier.force(type_).probed()? else {
                return Ok(None);
            };
            if let Some(built) = self.built(&forced)? {
                return Ok(Some(built));
            }
            self.given(&forced)
        })
    }

    /// `candidate`, where the certifier's typing accepts it at `type_`.
    fn tested(&mut self, candidate: Term, type_: &Term) -> Result<Option<Term>, Error> {
        Ok(check(self.certifier, &candidate, type_)
            .probed()?
            .map(|()| candidate))
    }

    /// A value of `type_`, forced, built from its formers.
    fn built(&mut self, type_: &Term) -> Result<Option<Term>, Error> {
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
                    | Intrinsic::HandleType => return self.stated(type_),
                    // An operation standing unreduced, a type among them, is no former.
                    _ => return Ok(None),
                };
                self.tested(Term::intrinsic(literal), type_)
            }
            Subterm::Sort(sort) if !sort.quality.is_prop() => {
                self.tested(Term::tuple_type_unit(), type_)
            }
            Subterm::FuncType(FuncType { telescope }) => self.function(telescope, type_),
            Subterm::TupleType(TupleType { telescope }) => {
                let Some(fields) = self.entries(telescope.clone(), vec![None; telescope.len()])?
                else {
                    return Ok(None);
                };
                let value = Term::tuple(fields.into_iter().map(|(_, field)| field));
                self.tested(value, type_)
            }
            Subterm::InductType(family) => {
                let declaration = self
                    .certifier
                    .induct_decl(&family.name)
                    .cloned()
                    .ok_or(Error::Undeclared(family.name))?;
                self.entering(family.name, type_, |building| {
                    building.constructed(&declaration, family, type_)
                })
            }
            Subterm::StructType(record) => {
                let declaration = self
                    .certifier
                    .struct_decl(&record.name)
                    .cloned()
                    .ok_or(Error::Undeclared(record.name))?;
                let fields = declaration
                    .at(&record.universes)
                    .fields_at(&record.params)?;
                let read = vec![None; fields.len()];
                let Some(fields) = self.entering(record.name, type_, |building| {
                    building.entries(fields, read)
                })?
                else {
                    return Ok(None);
                };
                let value = Term::struct_at(
                    record.name,
                    record.universes.clone(),
                    record.params.clone(),
                    fields.into_iter().map(|(_, field)| field),
                );
                self.tested(value, type_)
            }
            // A type of no former is built from none: a variable, a proposition's sort, or a type that stands unreduced.
            _ => Ok(None),
        }
    }

    /// A function answering a value of what `telescope` ends in, its parameters taken as given while it is built.
    fn function(
        &mut self,
        telescope: &Telescope<Term>,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        let bracket = self.certifier.open_bracket();
        let (givens, opened, stated) = (self.givens.len(), self.opened.len(), self.stated.len());
        let mut cursor = telescope.cursor();
        while let Some(Entry { mark, domain, .. }) = cursor.entry() {
            let binder = cursor.advance_fresh(|hint| self.certifier.fresh(hint));
            self.certifier.assume(&binder, &domain);
            self.givens.push(Term::free_var(&binder));
            self.opened.push((mark, binder, domain));
        }
        let body = cursor.body().expect("a cursor past every entry");
        let answered = self.value(&body);
        let parameters = self.opened.split_off(opened);
        self.givens.truncate(givens);
        self.certifier.close_bracket(bracket);
        // A carrier stated under the parameters is a function of them, closed over every one, so it stands where the function is typed.
        for (name, type_) in &self.stated[stated..] {
            self.certifier.assume(name, type_);
        }
        let Some(answered) = answered? else {
            return Ok(None);
        };
        self.tested(Term::func_marked(parameters, answered), type_)
    }

    /// A local standing for a value of `carrier`, an effect's: a function over the parameters opened around it, applied to them.
    fn stated(&mut self, carrier: &Term) -> Result<Option<Term>, Error> {
        let name = self.certifier.fresh(None);
        let (type_, value) = match self.opened.is_empty() {
            true => (carrier.clone(), Term::free_var(&name)),
            false => (
                Term::func_type_marked(self.opened.clone(), carrier.clone()),
                Term::apply_marked(
                    Term::free_var(&name),
                    self.opened
                        .iter()
                        .map(|(mark, binder, _)| (*mark, Term::free_var(binder))),
                ),
            ),
        };
        self.certifier.assume(&name, &type_);
        self.stated.push((name, type_));
        self.tested(value, carrier)
    }

    /// Whatever `within` builds of `instance`, the family or structure `former` forced at its head, which has no value where [`enters`] does not let it be entered.
    fn entering<T>(
        &mut self,
        former: Global,
        instance: &Term,
        within: impl FnOnce(&mut Self) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        if !enters(&self.entered, former, instance) {
            return Ok(None);
        }
        self.entered.push((former, instance.clone()));
        let built = within(self);
        self.entered.pop();
        built
    }

    /// A value of `family` from the first of its constructors whose payload is built and typed.
    fn constructed(
        &mut self,
        declaration: &InductDecl,
        family: &InductType,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        let instance = declaration.at(&family.universes);
        for tag in declaration.constructor_order() {
            let payload = instance
                .payload(tag, &family.params)
                .expect("a tag of the declaration's own order")?;
            let Some(read) = self.read_off(&payload, |targets| targets, &family.indices)? else {
                continue;
            };
            let Some(payload) = self.entries(payload, read)? else {
                continue;
            };
            let value = Term::variant_at(
                family.name,
                family.universes.clone(),
                family.params.clone(),
                tag.clone(),
                payload.into_iter().map(|(_, value)| value),
            );
            if let Some(value) = self.tested(value, type_)? {
                return Ok(Some(value));
            }
        }
        Ok(None)
    }

    /// A value of every entry of `telescope` with its mark, each read at those built before it: the argument `read` holds at its position, where it names no member of a group being checked and the certifier's typing accepts it there, and a value built where `read` holds none. `read` holds a position for every entry.
    fn entries<B: Bound>(
        &mut self,
        telescope: Telescope<B>,
        read: Vec<Option<Term>>,
    ) -> Result<Option<Vec<(Plicity, Term)>>, Error> {
        let mut built = Vec::new();
        let mut read = read.into_iter();
        let mut cursor = telescope.cursor();
        while let Some(Entry { mark, domain, .. }) = cursor.entry() {
            let found = match read.next().expect("a position read for every entry") {
                Some(argument)
                    if self
                        .checked
                        .iter()
                        .any(|member| argument.mentions_free(member)) =>
                {
                    None
                }
                Some(argument) => self.tested(argument, &domain)?,
                None => self.value(&domain)?,
            };
            let Some(value) = found else {
                return Ok(None);
            };
            built.push((mark, value.clone()));
            cursor.advance(value);
        }
        Ok(Some(built))
    }

    /// The argument read for each entry of `telescope` off `asked`, where what it ends in, the terms `answered` makes of its body, names that entry ([`read_at`]): what a given function answers off the type asked, what a constructor targets off the indices of the family asked. `None` where a term matched has no value at the type level.
    fn read_off<B: Bound>(
        &mut self,
        telescope: &Telescope<B>,
        answered: impl FnOnce(B) -> Vec<Term>,
        asked: &[Term],
    ) -> Result<Option<Vec<Option<Term>>>, Error> {
        let bracket = self.certifier.open_bracket();
        let read = self.reading(telescope, answered, asked);
        self.certifier.close_bracket(bracket);
        read
    }

    /// [`Building::read_off`] with its parameters opened as given, in a bracket it closes.
    fn reading<B: Bound>(
        &mut self,
        telescope: &Telescope<B>,
        answered: impl FnOnce(B) -> Vec<Term>,
        asked: &[Term],
    ) -> Result<Option<Vec<Option<Term>>>, Error> {
        let mut parameters = Vec::new();
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let binder = cursor.advance_fresh(|hint| self.certifier.fresh(hint));
            self.certifier.assume(&binder, &domain);
            parameters.push(binder);
        }
        let answered = answered(cursor.body().expect("a cursor past every entry"));
        assert_eq!(
            answered.len(),
            asked.len(),
            "as many terms answered as asked"
        );
        let mut read = vec![None; parameters.len()];
        for (answer, asked) in iter::zip(&answered, asked) {
            let Some(answer) = self.certifier.force(answer).probed()? else {
                return Ok(None);
            };
            let Some(asked) = self.certifier.force(asked).probed()? else {
                return Ok(None);
            };
            read_at(&answer, &asked, &parameters, &mut read);
        }
        Ok(Some(read))
    }

    /// A value of `type_` the scope gives: made of a local, innermost first.
    fn given(&mut self, type_: &Term) -> Result<Option<Term>, Error> {
        for given in self.givens.clone().into_iter().rev() {
            if self.applying.contains(&given) {
                continue;
            }
            if let Some(value) = self.made_of(&given, given.clone(), type_, &mut Vec::new())? {
                return Ok(Some(value));
            }
        }
        Ok(None)
    }

    /// A value of `type_` made of `part`, the given `root` or a part of one: itself, a field or a component of it, or it applied to arguments read off `type_` and values built for the rest of its parameters. `opened` holds the structures whose fields are being read, each by its name and the instance it is read at, read further where [`enters`] lets it be.
    fn made_of(
        &mut self,
        root: &Term,
        part: Term,
        type_: &Term,
        opened: &mut Vec<(Global, Term)>,
    ) -> Result<Option<Term>, Error> {
        recurse(|| {
            if let Some(value) = self.tested(part.clone(), type_)? {
                return Ok(Some(value));
            }
            let Some(own) = infer(self.certifier, &part).probed()? else {
                return Ok(None);
            };
            let Some(own) = self.certifier.force(&own).probed()? else {
                return Ok(None);
            };
            match &*own {
                Subterm::StructType(record) if enters(opened, record.name, &own) => {
                    let count = self
                        .certifier
                        .struct_decl(&record.name)
                        .ok_or(Error::Undeclared(record.name))?
                        .field_count();
                    opened.push((record.name, own.clone()));
                    let mut found = None;
                    for index in 0..count {
                        let field = Term::proj_struct(part.clone(), record.name, index);
                        found = self.made_of(root, field, type_, opened)?;
                        if found.is_some() {
                            break;
                        }
                    }
                    opened.pop();
                    Ok(found)
                }
                Subterm::TupleType(TupleType { telescope }) => {
                    for index in 0..telescope.len() {
                        let component = Term::proj(part.clone(), index);
                        if let Some(value) = self.made_of(root, component, type_, opened)? {
                            return Ok(Some(value));
                        }
                    }
                    Ok(None)
                }
                Subterm::FuncType(FuncType { telescope }) => {
                    let Some(read) =
                        self.read_off(telescope, |answer| vec![answer], slice::from_ref(type_))?
                    else {
                        return Ok(None);
                    };
                    self.applying.push(root.clone());
                    let arguments = self.entries(telescope.clone(), read);
                    self.applying.pop();
                    let Some(arguments) = arguments? else {
                        return Ok(None);
                    };
                    self.made_of(root, Term::apply_marked(part, arguments), type_, opened)
                }
                // A part that is no structure, tuple or function holds no other part.
                _ => Ok(None),
            }
        })
    }
}

/// Read into `read` what stands in `asked` where `answer` names one of `parameters`, at the first place it does: through an application of as many arguments, a family or a structure of the same name and an intrinsic of the same kind, part for part. No binder is entered, and no other former is read into.
fn read_at(answer: &Term, asked: &Term, parameters: &[Free], read: &mut [Option<Term>]) {
    recurse(|| {
        if let Subterm::Var(var) = &**answer
            && let Some(free) = var.as_free()
            && let Some(position) = parameters.iter().position(|parameter| parameter == free)
        {
            read[position].get_or_insert_with(|| asked.clone());
            return;
        }
        let parts: Vec<(&Term, &Term)> = match (&**answer, &**asked) {
            (Subterm::Apply(answer), Subterm::Apply(asked))
                if answer.arguments.len() == asked.arguments.len() =>
            {
                iter::once((&answer.head, &asked.head))
                    .chain(iter::zip(answer.params(), asked.params()))
                    .collect()
            }
            (Subterm::InductType(answer), Subterm::InductType(asked))
                if answer.name == asked.name =>
            {
                iter::zip(
                    answer.params.iter().chain(&answer.indices),
                    asked.params.iter().chain(&asked.indices),
                )
                .collect()
            }
            (Subterm::StructType(answer), Subterm::StructType(asked))
                if answer.name == asked.name =>
            {
                iter::zip(&answer.params, &asked.params).collect()
            }
            (Subterm::Intrinsic(answer), Subterm::Intrinsic(asked))
                if mem::discriminant(answer) == mem::discriminant(asked)
                    && answer.operands().len() == asked.operands().len() =>
            {
                iter::zip(answer.operands(), asked.operands()).collect()
            }
            // Two formers that differ, a binder, a variable that is no parameter, a name and a sort: none holds a part read here.
            _ => Vec::new(),
        };
        for (answer, asked) in parts {
            read_at(answer, asked, parameters, read);
        }
    });
}

/// Whether the family or structure `former` may be entered at `instance` inside those `entered`, innermost last: where it is not among them, or at a proper part of the instance it was last entered at, `Twice(Nat)` inside `Twice(Twice(Nat))`. Anywhere else it has no value: met again at the same instance it is data that never ends, and at one that is no part of the last, `Nest(List(A))` inside `Nest(A)` or `Acc(R)(y)` at each fresh `y`, the search would go on without end. Each former's instances on a path shrink, so the search ends, as Haskell 98's instance resolution does by holding an instance's context to the variables of its head.
fn enters(entered: &[(Global, Term)], former: Global, instance: &Term) -> bool {
    entered
        .iter()
        .rev()
        .find(|(name, _)| *name == former)
        .is_none_or(|(_, outer)| outer != instance && outer.mentions_term(instance))
}
