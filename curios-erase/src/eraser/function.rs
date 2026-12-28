//! Functions and saturated application.
//!
//! A lambda reserves its arena identity, takes one parameter for each binder of its telescope, erases its body into an owned block, and is bound by a one-member `Functions` statement at its defining position; the expression's operand is the function atom. No captures are stored anywhere — free values are derived by analysis.
//!
//! **A function's runtime arity is its telescope's length.** Whether a binder carries anything is read off its type, and a function value stands at several types: the one it is checked against where it is written, with a caller's arguments substituted in, and the one its callee declares, with a variable where that argument goes. One reads a parameter as a proof or a type where the other reads a variable, so an arity decided by either is an arity the other does not have. Nothing is decided: every binder is a parameter, and what a proof or a type passes for one is the content-free stand-in. A parameter nothing reads is the optimizer's to remove, where it sees every call (`curios-cps`).
//!
//! Application evaluates head first, then its arguments in order (under the operand law the erasure order *is* the runtime order). No application is walked at a proof or a type: every place that holds a value asks [`Eraser::kept_operand`] first, a function's body among them. Every argument has its slot; one whose type here is a proof or a type fills it with its stand-in rather than a materialized witness (proof irrelevance — the slot stays, only its contents collapse).

use {
    super::{Eraser, Outcome},
    crate::{Error, advance_assumed, emitted, reduced},
    curios_cert::Reader,
    curios_common::{Plicity, recurse},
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
                        // Every binder is a parameter, a proof's and a type's among them: see the module documentation. Each states what its type says of it, read off the type the function is checked at, which is the one every argument it is handed has.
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
            // A body answering a proof or a type is its stand-in, as every slot that holds one is: a call of the function is read by nothing that runs, and the body may read what erasure left unbound.
            let erased =
                self.in_body(|lowering| lowering.kept_operand(context, &body, &output, None))?;
            let terminator = match erased {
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
    ///
    /// The one argument not computed is the side a function carrying a value along an equation is applied to ([`Func::kept_side`](curios_core::Func::kept_side)): elaboration writes that function for a match whose goal names the side, and nothing the function answers reads it, whoever wrote it.
    fn erase_redex(
        &mut self,
        context: &mut Reader,
        func: &curios_core::Func,
        arguments: &[curios_core::Term],
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let equality = curios_core::Global::Authored(self.syntax.equality.family.qualifier());
        let carries = func.kept_side(&equality, || context.fresh(None)).is_some();

        context.scoped(|context| {
            let mut cursor = func.telescope.cursor();
            for (position, argument) in arguments.iter().enumerate() {
                let curios_core::Entry {
                    mark,
                    hint: label,
                    domain,
                    ..
                } = cursor
                    .entry()
                    .expect("a lambda applied in full has an entry for each argument");
                let name = context.fresh(label);
                // Left unbound, never bound to a stand-in: a read this missed stops the compiler rather than answering a value the program did not compute.
                if !(carries && position == 0) {
                    let operand = self.in_hidden(mark != Plicity::Explicit, |lowering| {
                        lowering.kept_operand(context, argument, &domain, label)
                    })?;
                    let atom = emitted!(operand);
                    self.environment.bind(name, atom);
                }
                context.bind(&name, &domain, argument);
                cursor.advance(curios_core::Term::free_var(&name));
            }
            let body = cursor.body().expect("a cursor past every entry");

            self.walk(context, &body, expected, hint)
        })
    }

    /// Erase a value held in a slot. A slot is there whatever it holds, but this instantiation can make what it holds a proof or a type, which carries no runtime content: proof irrelevance fills the slot with a content-free stand-in — the unit constant, or, for a *function* a callee may apply, a function of that type's arity returning it — rather than materializing a witness no runtime code reads.
    ///
    /// A `let` binding is a kept slot too: the name stays bound for the tail, and a proof or a type bound to it is not computed. Nothing is lost by that. No term outside `Io` performs an effect, so the value performed nothing; what the program goes on to say of it rests on its type having a value and not on the value being computed; and what computing it could have done is refuse on a run-time carrier, or never return, neither of which a proof should be able to give a program.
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
        let Some(ft) = function_type(context, type_)? else {
            return Ok(self.unit());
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
            let result = recurse(|| self.proof_stub(context, &output))?;
            Ok(self
                .builder
                .seal_block(curios_anf::Terminator::Return(result)))
        })?;

        self.builder.define_function(function, None, params, body);
        self.builder.let_functions(vec![function]);
        Ok(curios_anf::Atom::Function(function))
    }
}

/// The function type `type_` is, or `None` where it is none, asked of the type's arms before it is reduced ([`Reader::arm_heads`]).
///
/// **What a proposition a match computes is spared.** It reduces to an arm by evaluating what the match is on, which may run an accumulation the checkers ran already; where no arm is a function type its stand-in is the unit constant whichever arm it takes, with nothing evaluated.
pub fn function_type(
    context: &mut Reader,
    type_: &curios_core::Term,
) -> Result<Option<curios_core::FuncType>, Error> {
    if context
        .arm_heads(type_)
        .is_some_and(|heads| !heads.function)
    {
        return Ok(None);
    }
    Ok(
        match curios_core::Term::unwrap_or_clone(reduced(context, type_)?) {
            curios_core::Subterm::FuncType(function) => Some(function),
            _ => None,
        },
    )
}
