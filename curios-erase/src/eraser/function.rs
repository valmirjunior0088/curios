//! Functions and saturated application.
//!
//! A lambda reserves its arena identity, takes one parameter for each binder of its telescope, erases its body into an owned block, and is bound by a one-member `Functions` statement at its defining position; the expression's operand is the function atom. No captures are stored anywhere — free values are derived by analysis.
//!
//! **A function's runtime arity is its telescope's length.** Whether a binder carries anything is read off its type, and a function value stands at several types: the one it is checked against where it is written, with a caller's arguments substituted in, and the one its callee declares, with a variable where that argument goes. One reads a parameter as a proof or a type where the other reads a variable, so an arity decided by either is an arity the other does not have. Nothing is decided: every binder is a parameter, and what a proof or a type passes for one is the content-free stand-in. A parameter nothing reads is the optimizer's to remove, where it sees every call (`curios-cps`).
//!
//! An application computes its arguments first, in the order they are written through every list it fills, and then makes its calls (under the operand law the erasure order *is* the runtime order). No application is walked at a proof or a type: every place that holds a value asks [`Eraser::kept_operand`] first, a function's body among them. Every argument has its slot; one whose type here is a proof or a type fills it with its stand-in rather than a materialized witness (proof irrelevance — the slot stays, only its contents collapse).

use {
    super::{Eraser, Outcome},
    crate::{Error, advance_assumed, emitted, reduced},
    curios_cert::Reader,
    curios_common::{Plicity, recurse},
    curios_core::Build,
    std::slice,
};

/// One application of a spine, its arguments still to be computed.
struct Applied {
    params: Vec<curios_core::Term>,
    /// What its head takes, as [`Self::head_type`] states it.
    telescope: curios_core::Telescope<curios_core::Term>,
    head_type: curios_core::Term,
    /// What it comes to.
    type_: curios_core::Term,
    /// Where it stands, for an error of it, where the walk around it does not say.
    extent: Option<curios_core::Extent>,
}

/// The lambda `apply` hands every argument it takes, where its head is one written there: a `let` ([`Eraser::erase_redex`]).
fn applied_in_full(apply: &curios_core::Apply) -> Option<&curios_core::Func> {
    match &*apply.head {
        curios_core::Subterm::Func(func) if func.telescope.len() == apply.params().count() => {
            Some(func)
        }
        _ => None,
    }
}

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
                self.with_owner(name, |eraser| {
                    eraser.define_lambda(context, function, func, expected, Some(&hint))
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
                self.in_body(|eraser| eraser.kept_operand(context, &body, &output, None))?;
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

    /// Erase an application with those its head nests, `f(a)(b)` as one spine: the function it all starts at, then every argument in the order it is written, through every list, and then the calls.
    ///
    /// So nothing stands between a call that answers a function and the application of what it answers, which the optimizer makes one call of. Inside a hidden argument the head is walked by itself, since each term there is bound once ([`Eraser::walk`]).
    pub fn erase_apply(
        &mut self,
        context: &mut Reader,
        apply: &curios_core::Apply,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        if let Some(func) = applied_in_full(apply) {
            let params = apply.params().cloned().collect::<Vec<_>>();
            return self.erase_redex(context, func, &params, hint);
        }

        // Outermost first, as the heads are gone down.
        let mut spine = vec![self.in_spine(context, apply, expected.clone(), None)?];
        let mut head = &apply.head;
        while !self.hidden.entered
            && let curios_core::Subterm::Apply(inner) = &**head
            && applied_in_full(inner).is_none()
        {
            let type_ = spine[spine.len() - 1].head_type.clone();
            spine.push(self.in_spine(context, inner, type_, head.extent())?);
            head = &inner.head;
        }

        let mut callee =
            emitted!(self.walk(context, head, &spine[spine.len() - 1].head_type, None)?);

        // Every argument has its slot, which is what makes the call's arity the callee's whatever type either is read at; each is erased against its instantiated (dependent) domain, a proof or a type there as the stand-in.
        let mut computed = Vec::with_capacity(spine.len());
        for applied in spine.iter().rev() {
            let telescope = applied.telescope.clone();
            match self
                .slots(context, telescope, &applied.params)
                .map_err(|error| error.at_opt(applied.extent))?
            {
                Ok(arguments) => computed.push(arguments),
                Err(diverged) => return Ok(diverged),
            }
        }

        // The last is the application this was asked of, which the statement is named after.
        let calls = spine.iter().rev().zip(computed).enumerate();
        for (depth, (applied, arguments)) in calls {
            let hint = hint.filter(|_| depth + 1 == spine.len());
            let call = curios_anf::Rhs::Apply { callee, arguments };
            callee = emitted!(
                self.bind_stated(context, hint, call, &applied.type_)
                    .map_err(|error| error.at_opt(applied.extent))?
            );
        }

        Ok(Outcome::Emitted(callee))
    }

    /// `apply` as its spine holds it: its arguments, and the function type its head is read at.
    fn in_spine(
        &mut self,
        context: &mut Reader,
        apply: &curios_core::Apply,
        type_: curios_core::Term,
        extent: Option<curios_core::Extent>,
    ) -> Result<Applied, Error> {
        let head_type = self
            .type_of(context, &apply.head)
            .and_then(|head_type| reduced(context, &head_type))
            .map_err(|error| error.at_opt(extent))?;
        let telescope = match &*head_type {
            curios_core::Subterm::FuncType(curios_core::FuncType { telescope, .. }) => {
                telescope.clone()
            }
            _ => unreachable!("erase: applied a non-function"),
        };
        let params = apply.params().cloned().collect::<Vec<_>>();
        assert_eq!(
            params.len(),
            telescope.len(),
            "erase: application arity disagrees with the function type",
        );

        Ok(Applied {
            params,
            telescope,
            head_type,
            type_,
            extent,
        })
    }

    /// Erase a literal lambda applied in full: at run time the `let` it is, each argument erased once at the domain the arguments before it give it, a proof or a type there as the stand-in, and named by its parameter; and to every type the function it is, each parameter assumed at its declared domain and never defined as its argument, which is how the certifier typed the body.
    ///
    /// **An arm of the body may solve a parameter, as none solves what a definition names.** `match e | refl() => Nat end` at `e: Eq()(Type, g(n))`, whose goal is `g(n)`, is `((X, e') => match e' | refl() => Nat end)(g(n), e)`, and its arm answers a type because the case makes `X` be `Type`. Defined as `g(n)`, `X` is solved by no case, and the arm is walked for a value it does not hold.
    ///
    /// The arguments not computed are those a parameter stands for in types alone ([`sides_in_types_alone`]): the side a function carrying a value along an equation is applied to, and each index a value is handed over with. Elaboration writes such a function for a match, and nothing it answers reads them, whoever wrote it.
    fn erase_redex(
        &mut self,
        context: &mut Reader,
        func: &curios_core::Func,
        arguments: &[curios_core::Term],
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let equality = curios_core::Global::Authored(self.syntax.equality.family.authored());
        let uncomputed = sides_in_types_alone(func, &equality, || context.fresh(None));

        context.scoped(|context| {
            // The domains an argument is erased at, over the arguments, beside those a parameter is assumed at, over the parameters.
            let mut given = func.telescope.cursor();
            let mut assumed = func.telescope.cursor();
            for (position, argument) in arguments.iter().enumerate() {
                let curios_core::Entry {
                    mark,
                    hint: label,
                    domain,
                    ..
                } = given
                    .entry()
                    .expect("a lambda applied in full has an entry for each argument");
                // Left unbound, never bound to a stand-in: a read this missed stops the compiler rather than answering a value the program did not compute.
                let atom = match uncomputed.contains(&position) {
                    true => None,
                    false => {
                        let operand = self.in_hidden(mark != Plicity::Explicit, |eraser| {
                            eraser.kept_operand(context, argument, &domain, label)
                        })?;
                        Some(emitted!(operand))
                    }
                };
                given.advance(argument.clone());

                let curios_core::Entry { domain, .. } = assumed
                    .entry()
                    .expect("a lambda applied in full has an entry for each argument");
                let name = advance_assumed(context, &mut assumed, &domain);
                if let Some(atom) = atom {
                    self.environment.bind(name, atom);
                }
            }
            let body = assumed.body().expect("a cursor past every entry");

            self.walk_inferred(context, &body, hint)
        })
    }

    /// Walk the body of a lambda applied where it stands at the type the certifier inferred of it: the application's own names the arguments, where every type in the body names the parameters.
    ///
    /// **The type is asked of what the body ends in, and of nothing on the way there.** A `let` and an applied lambda have the type of their own tail, so a chain of them, each the body of the one around it, is typed once at its end and not again at every level.
    fn walk_inferred(
        &mut self,
        context: &mut Reader,
        term: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        match &**term {
            curios_core::Subterm::Let(binding) => recurse(|| {
                context.scoped(|context| {
                    let tail = match self.bind_let(context, binding)? {
                        Ok(tail) => tail,
                        Err(diverged) => return Ok(diverged),
                    };

                    self.walk_inferred(context, &tail, hint)
                })
            }),
            curios_core::Subterm::Apply(apply) if let Some(func) = applied_in_full(apply) => {
                let arguments = apply.params().cloned().collect::<Vec<_>>();

                recurse(|| self.erase_redex(context, func, &arguments, hint))
            }
            _ => {
                let type_ = self.type_of(context, term)?;

                self.walk(context, term, &type_, hint)
            }
        }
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

/// The places of the parameters whose arguments no run computes: each `x` that a later parameter proves to be another term, `e: equality(s, x)`, alone or in a tuple of such, where `func` is a match on a parameter of its own and no arm of it names `x`. `equality` is the family of equations and `fresh` a binder nothing names.
///
/// ```text
/// (x: Code, held: On(x), e: equality(s, x)) => let answer: T = match held | on(b) => … end; answer
/// ```
///
/// Elaboration writes a match as such a function: on an equation whose goal names its side ([`Func::kept_side`](curios_core::Func::kept_side)), and on a value whose arms are to be told its indices. What it puts for them stands in types alone, the later parameters', the goal's and the one the answer is stated at. A match on a proof reads its payload off the instance it states, so it names what that does: an equation's is its left side, the first of the two that gives it, `z` in `match e | refl(@z) => …`.
fn sides_in_types_alone(
    func: &curios_core::Func,
    equality: &curios_core::Global,
    mut fresh: impl FnMut() -> curios_core::Free,
) -> Vec<usize> {
    let mut telescope = func.telescope.cursor();
    let (mut parameters, mut sides) = (Vec::new(), Vec::new());
    while let Some(entry) = telescope.entry() {
        if let curios_core::Subterm::InductType(curios_core::InductType { name, indices, .. }) =
            &*entry.domain
            && name == equality
            && let [left, right] = indices.as_slice()
        {
            let put = match &**right {
                curios_core::Subterm::Tuple(tuple) => tuple.fields.as_slice(),
                _ => slice::from_ref(right),
            };
            sides.extend(
                put.iter()
                    .filter(|side| {
                        matches!(&***side, curios_core::Subterm::Var(var)
                if var.as_free().is_some_and(|name| !left.mentions_free(name)))
                    })
                    .cloned(),
            );
        }
        let parameter = curios_core::Term::free_var(&fresh());
        telescope.advance(parameter.clone());
        parameters.push(parameter);
    }
    let Some(body) = telescope.body() else {
        return Vec::new();
    };
    let answer = match &*body {
        curios_core::Subterm::Let(block)
            if let [binding] = block.bindings()
                && *block.tail().open(&[&curios_core::Term::prop()])
                    == *curios_core::Term::prop() =>
        {
            binding.value()
        }
        _ => &body,
    };
    let curios_core::Subterm::Match(curios_core::Match {
        head,
        cases:
            curios_core::Cases::Induct {
                cases,
                default,
                stated,
                ..
            },
        ..
    }) = &**answer
    else {
        return Vec::new();
    };
    if !parameters.contains(head) {
        return Vec::new();
    }
    let is_named = |side: &curios_core::Term| {
        let names = |term: &curios_core::Term| term.mentions_term(side);

        head == side
            || cases.iter().any(|(_, arm)| names(arm.body().body()))
            || default.as_ref().is_some_and(names)
            || stated.as_ref().is_some_and(|stated| match &**stated {
                curios_core::Subterm::InductType(instance) if instance.name == *equality => {
                    instance.indices.first().is_some_and(names)
                }
                _ => names(stated),
            })
    };

    parameters
        .iter()
        .enumerate()
        .filter(|(_, parameter)| sides.contains(parameter) && !is_named(parameter))
        .map(|(place, _)| place)
        .collect()
}
