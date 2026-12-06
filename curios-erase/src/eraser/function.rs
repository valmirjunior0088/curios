//! Functions and saturated application.
//!
//! A lambda reserves its arena identity, takes one parameter for each binder of its telescope, erases its body into an owned block, and is bound by a one-member `Functions` statement at its defining position; the expression's operand is the function atom. No captures are stored anywhere — free values are derived by analysis.
//!
//! **A function's runtime arity is its telescope's length.** Whether a binder carries anything is read off its type, and a function value stands at several types: the one it is checked against where it is written, with a caller's arguments substituted in, and the one its callee declares, with a variable where that argument goes. One reads a parameter as a proof or a type where the other reads a variable, so an arity decided by either is an arity the other does not have. Nothing is decided: every binder is a parameter, and what a proof or a type passes for one is the content-free stand-in. A parameter nothing reads is the optimizer's to remove, where it sees every call (`curios-cps`).
//!
//! Application evaluates head first, then its arguments in order (under the operand law the erasure order *is* the runtime order). An application at an erasable (proof-/type-producing) function type whose callee is not a direct function reference is erased content applied to arguments — it collapses to the unit constant; a direct function reference keeps its call, because a never-returning host effect is proof-typed but must run. Every argument has its slot; one whose type here is a proof or a type fills it with the unit constant rather than a materialized witness (proof irrelevance — the slot stays, only its contents collapse).

use {
    super::{Eraser, Outcome},
    crate::{Error, advance_assumed, emitted, inferred, reduced},
    curios_cert::Reader,
    curios_core::Build,
};

impl Eraser<'_> {
    pub fn erase_func(
        &mut self,
        context: &mut Reader,
        func: &curios_core::Func,
        written: Option<curios_core::Extent>,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let function = self.builder.reserve_function();
        // A lambda no statement names is shown by where it is written, in a refusal that reaches it.
        if let (None, Some(written)) = (hint, written) {
            self.names.written.insert(function, written);
        }
        // A lambda in argument position carries no statement to be named after; it takes its owner's name instead of none at all.
        let name = hint.map(str::to_string).or_else(|| self.derived_hint());
        match name {
            Some(name) => {
                let hint = name.clone();
                self.with_owner(name, |lowering| {
                    lowering.define_lambda(context, function, func, expected, Some(&hint))
                })?;
            }
            None => self.define_lambda(context, function, func, expected, None)?,
        }
        self.builder.let_functions(vec![function]);
        Ok(Outcome::Emitted(curios_anf::Atom::Function(function)))
    }

    /// Erase a lambda into a previously reserved function identity — shared by the expression form above (which reserves and binds it) and recursive groups (which reserve every member first for mutual visibility).
    pub fn define_lambda(
        &mut self,
        context: &mut Reader,
        function: curios_anf::FunctionId,
        func: &curios_core::Func,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<(), Error> {
        let ft = match curios_core::Term::unwrap_or_clone(reduced(context, expected)?) {
            curios_core::Subterm::FuncType(ft) => ft,
            // Elaborate already checked this function against a function type.
            _ => unreachable!("erase: function checked against non-function type"),
        };

        let mut params = Vec::new();

        let body = context.scoped(|context| -> Result<_, Error> {
            // Walk the lambda's telescope (whose `Done` is the body) alongside the checked function type's telescope (whose `Done` is the output type), opening both with one fresh variable per binder.
            let type_telescope = ft.telescope;
            let mut walk = curios_core::Lockstep::new(&func.telescope, &type_telescope);
            let (body, output) = loop {
                match walk.step() {
                    curios_core::Step::Bodies(body, output) => break (body, output),
                    curios_core::Step::Entries {
                        hint, right: type_, ..
                    } => {
                        // Every binder is a parameter, a proof's and a type's among them: see the module documentation. Each states the register its type names, read off the type the function is checked at, which is the one every argument it is handed has.
                        let label = hint.map(str::to_string);
                        let name = advance_assumed(context, &mut walk, &type_);
                        let param = self.builder.value(label);
                        self.state(context, param, &type_)?;
                        self.environment.bind(name, curios_anf::Atom::Value(param));
                        params.push(param);
                    }
                    curios_core::Step::Mismatch => {
                        unreachable!("erase: function/type telescope arity mismatch")
                    }
                }
            };

            self.builder.open_block();
            let terminator = match self.walk(context, &body, &output, None)? {
                Outcome::Emitted(atom) => curios_anf::Terminator::Return(atom),
                Outcome::Diverged(terminator) => terminator,
            };

            Ok(self.builder.seal_block(terminator))
        })?;

        self.builder
            .define_function(function, hint.map(str::to_string), params, body);
        Ok(())
    }

    pub fn erase_apply(
        &mut self,
        context: &mut Reader,
        apply: &curios_core::Apply,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let head = &apply.head;
        let params = apply.params().cloned().collect::<Vec<_>>();

        if let curios_core::Subterm::Func(func) = &**head
            && func.telescope.len() == params.len()
        {
            return self.erase_redex(context, func, &params, expected, hint);
        }

        let head_type = self.type_of(context, head)?;
        let head_type = reduced(context, &head_type)?;
        let ft = match &*head_type {
            curios_core::Subterm::FuncType(curios_core::FuncType { telescope, .. }) => {
                telescope.clone()
            }
            _ => unreachable!("erase: applied a non-function"),
        };
        assert_eq!(
            params.len(),
            ft.len(),
            "erase: application arity disagrees with the function type",
        );

        let callee = emitted!(self.walk(context, head, &head_type, None)?);

        // A proof-valued callee that is not a direct function reference is erased content standing where a function was expected — a projection of an erased field, a dropped binder, or a wrapper call returning an erased method: the application is proof content and collapses to the unit constant. The check is value-driven, not type-driven: a *direct* function reference keeps its call even at an erasable type. Nothing that must run is proof-typed — `exit` yields `Io(A)`, which never erases, and a foreign result is a wire type — so the call kept here is to a total, pure function whose result nothing reads, left for the optimizer to drop rather than decided here.
        if !matches!(callee, curios_anf::Atom::Function(_))
            && self.is_erasable(context, &head_type)?
        {
            return Ok(Outcome::Emitted(self.unit()));
        }

        // A `Prop` family's constructor is the one direct call that *has* to be dropped here: its layout keeps no payload (see `build_induct_row`), and its arguments exist only to fill fields erasure has already removed — and they may mention binders erasure dropped, so walking them would compute over placeholder units.
        if self.is_proof_constructor(context, head)? {
            return Ok(Outcome::Emitted(self.unit()));
        }

        // Every argument has its slot, which is what makes the call's arity the callee's whatever type either is read at; each is erased against its instantiated (dependent) domain, a proof or a type there as the stand-in.
        let arguments = match self.slots(context, ft, &params)? {
            Ok(arguments) => arguments,
            Err(diverged) => return Ok(diverged),
        };

        self.bind_stated(
            context,
            hint,
            curios_anf::Rhs::Apply { callee, arguments },
            expected,
        )
    }

    /// Erase a literal lambda applied in full as the `let` it is: each parameter bound to its argument as [`erase_let`](Self::erase_let) binds a value — the argument erased once at the parameter's domain, a proof or a type there as the stand-in, and the parameter defined in the Core context so a dependent type reduces through it — then the body walked at the application's type. No type of the head is asked: a lambda's type is its body's under its binders, so asking it would type the body before walking it, and a chain of applied lambdas, each the body of the one around it, would be typed again at every level of the chain.
    fn erase_redex(
        &mut self,
        context: &mut Reader,
        func: &curios_core::Func,
        arguments: &[curios_core::Term],
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        context.scoped(|context| {
            let mut cursor = func.telescope.cursor();
            for argument in arguments {
                let curios_core::Entry {
                    hint: label,
                    domain,
                    ..
                } = cursor
                    .entry()
                    .expect("a lambda applied in full has an entry for each argument");
                let name = context.fresh(label);
                let atom = emitted!(self.kept_operand(context, argument, &domain, label)?);
                context.bind(&name, &domain, argument);
                self.environment.bind(name, atom);
                cursor.advance(curios_core::Term::free_var(&name));
            }
            let body = cursor.body().expect("a cursor past every entry");

            self.walk(context, &body, expected, hint)
        })
    }

    /// Erase a value held in a slot. A slot is there whatever it holds, but this instantiation can make what it holds a proof or a type, which carries no runtime content: proof irrelevance fills the slot with a content-free stand-in — the unit constant, or, for a *function* a callee may apply, a function of that type's arity returning it — rather than materializing a witness no runtime code reads.
    ///
    /// A `let` binding is a kept slot too: the name stays bound for the tail, and a proof or a type bound to it is not computed. Nothing is lost by that. No term outside `Io` performs an effect, so the value performed nothing; proof totality makes every proof total, and a type computes every unfolding of a definition that terminates, each one that may not left standing, so it would have returned; and what it could still have done is refuse on a run-time carrier, which is a behaviour no proof should be able to give a program.
    pub fn kept_operand(
        &mut self,
        context: &mut Reader,
        value: &curios_core::Term,
        type_: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        match self.is_erasable(context, type_)? {
            true => Ok(Outcome::Emitted(self.proof_stub(context, type_)?)),
            false => self.walk(context, value, type_, hint),
        }
    }

    /// The content-free stand-in for an erased value in a slot, shaped by the slot's type. A proof or a type is the unit constant. A proof-valued *function* — a `Type`-valued parameter instantiated at a proposition, `Nat/descend`'s `step` at a `Prop` family — is a function of its telescope's length whose body is the stand-in for its codomain, one layer per curried arrow: the callee applies what is in the slot, and applying the unit constant traps where applying this returns. The two sides of the seam agree as every call and its function do, on the telescope's length.
    fn proof_stub(
        &mut self,
        context: &mut Reader,
        type_: &curios_core::Term,
    ) -> Result<curios_anf::Atom, Error> {
        if never_a_function(context, type_)? {
            return Ok(self.unit());
        }
        let ft = match curios_core::Term::unwrap_or_clone(reduced(context, type_)?) {
            curios_core::Subterm::FuncType(ft) => ft,
            _ => return Ok(self.unit()),
        };

        let function = self.builder.reserve_function();
        let mut params = Vec::new();

        let body = context.scoped(|context| -> Result<_, Error> {
            let telescope = ft.telescope;
            let mut cursor = telescope.cursor();
            while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
                let name = context.fresh(None);
                context.assume(&name, &domain);
                params.push(self.builder.value(None));
                cursor.advance(curios_core::Term::free_var(&name));
            }
            let output = cursor.body().expect("a cursor past every entry");

            self.builder.open_block();
            let result = self.proof_stub(context, &output)?;
            Ok(self
                .builder
                .seal_block(curios_anf::Terminator::Return(result)))
        })?;

        self.builder.define_function(function, None, params, body);
        self.builder.let_functions(vec![function]);
        Ok(curios_anf::Atom::Function(function))
    }
}

/// Whether no instance of `type_` reduces to a function type, told without reducing what its head is applied to: a definition applied in full whose reduct at fresh arguments is a type former of another kind, or a `Bool` or `Nat` match on one of them whose every arm reduces to one, is no function whatever the arguments are, since reduction commutes with substitution. `false` where that does not tell, and the stand-in is shaped by the type reduced whole.
///
/// **What a decided bound is spared.** `Holds(c)` reduces to `True` or `False` by evaluating `c`, which a bound's `c` may do by running an accumulation the checkers ran already; at a fresh `c` it is a match on `c` whose arms are the two propositions, so its stand-in is the unit constant with `c` unevaluated.
fn never_a_function(context: &mut Reader, type_: &curios_core::Term) -> Result<bool, Error> {
    let curios_core::Subterm::Apply(apply) = &**type_ else {
        return Ok(false);
    };
    if named_head(&apply.head).is_none() {
        return Ok(false);
    }
    let head_type = inferred(context, &apply.head)?;
    let head_type = reduced(context, &head_type)?;
    let curios_core::Subterm::FuncType(ft) = &*head_type else {
        return Ok(false);
    };
    if ft.telescope.len() != apply.arguments.len() {
        return Ok(false);
    }

    context.scoped(|context| {
        let mut cursor = ft.telescope.cursor();
        let mut fresh = Vec::new();
        while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
            fresh.push(advance_assumed(context, &mut cursor, &domain));
        }
        let generalized = curios_core::Term::apply_marked(
            apply.head.clone(),
            apply
                .plicities()
                .zip(fresh.iter().map(curios_core::Term::free_var)),
        );

        reduces_to_no_function(context, &generalized, &fresh, NO_FUNCTION_DEPTH)
    })
}

/// How many matches on a fresh argument [`never_a_function`] reads through before it stops telling.
const NO_FUNCTION_DEPTH: usize = 4;

/// Whether `term`, reduced, is a type former that is no function type, or a `Bool` or `Nat` match on one of `fresh` whose every arm is, reading `depth` such matches at most. An arm is read without its case in force: where it is stuck without it, it is read as the match it is stuck on, so every way the case could reduce is read.
fn reduces_to_no_function(
    context: &mut Reader,
    term: &curios_core::Term,
    fresh: &[curios_core::Free],
    depth: usize,
) -> Result<bool, Error> {
    let reduct = reduced(context, term)?;
    Ok(match &*reduct {
        curios_core::Subterm::Sort(_)
        | curios_core::Subterm::InductType(_)
        | curios_core::Subterm::StructType(_)
        | curios_core::Subterm::TupleType(_) => true,
        curios_core::Subterm::Match(m) if depth > 0 => {
            let on_fresh = matches!(
                &*m.head,
                curios_core::Subterm::Var(var)
                    if var.as_free().is_some_and(|free| fresh.contains(free))
            );
            if !on_fresh {
                return Ok(false);
            }
            match &m.cases {
                curios_core::Cases::Bool {
                    false_case,
                    true_case,
                } => {
                    reduces_to_no_function(context, false_case, fresh, depth - 1)?
                        && reduces_to_no_function(context, true_case, fresh, depth - 1)?
                }
                curios_core::Cases::Switch { keys, default } => {
                    let mut every = reduces_to_no_function(context, default, fresh, depth - 1)?;
                    for arm in keys.bodies() {
                        every = every && reduces_to_no_function(context, arm, fresh, depth - 1)?;
                    }
                    every
                }
                curios_core::Cases::Induct { .. } | curios_core::Cases::FreeMonoid { .. } => false,
            }
        }
        _ => false,
    })
}

/// The definition a call's head names, and the instance it names it at, where the head is a reference to a declaration.
fn named_head(head: &curios_core::Term) -> Option<(&curios_core::Global, &curios_core::Universes)> {
    match &**head {
        curios_core::Subterm::Instance(curios_core::Instance { name, universes }) => {
            Some((name, universes))
        }
        _ => None,
    }
}

impl Eraser<'_> {
    /// Whether `head` names a constructor of a family that is a proposition at the call's sorts.
    ///
    /// The owning family is read off where the name is held: a constructor is a name its family's item declares, made of the family's entry, so the family it names ([`curios_core::Made::owner`]) is its family's by construction, where a kind an item states would be a claim. Splitting the name into a qualifier prefix and a last segment would instead ask whether some *other* declaration happens to be registered under this name's prefix — a question whose answer is only accidentally the same one, and which decides whether a call is dropped entirely.
    fn is_proof_constructor(
        &self,
        context: &mut Reader,
        head: &curios_core::Term,
    ) -> Result<bool, Error> {
        let Some((name, universes)) = named_head(head) else {
            return Ok(false);
        };
        let Some(owner) = self.constructor(name).and_then(curios_core::Made::owner) else {
            return Ok(false);
        };
        // The sort alone, rather than the declaration with every constructor: a call is erased in its own size. A constructor is its family's at the family's universes, so the call's instance is the family's.
        let Some(declaration) = context.induct_decl(&curios_core::Global::Authored(owner)) else {
            return Ok(false);
        };
        let result_sort = declaration.at(universes).result_sort()?;

        Ok(matches!(
            &*reduced(context, &result_sort)?,
            curios_core::Subterm::Sort(curios_core::Sort {
                quality: curios_core::Quality::Prop,
                level: _
            })
        ))
    }
}
