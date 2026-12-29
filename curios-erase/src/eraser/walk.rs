//! The expression walk: the eraser's state, its dispatch over every form, the names and lets it binds, and the builder plumbing each family of forms shares.
//!
//! The walk produces operands under the operand law rather than terms: [`Outcome::Emitted`] carries the atom a subexpression erased to, [`Outcome::Diverged`] carries the terminator that seals the innermost block when the subexpression provably never yields a value. Every non-atomic computation is bound by the builder at the point the walk reaches it, so evaluation order is statement order by construction.

use {
    super::{Eraser, Hidden, Readings},
    crate::{AtSorts, Environment, ErasedItem, Error, Export, Sorts, binder_shape, unreached},
    curios_cert::Reader,
    curios_common::{Keyed, Plicity, recurse},
    curios_core::{Bound, Build},
    curios_surface::SyntaxRegistry,
    std::collections::{BTreeMap, BTreeSet},
};

/// What one expression erased to. See the module documentation.
#[derive(Debug)]
pub enum Outcome {
    Emitted(curios_anf::Atom),
    Diverged(curios_anf::Terminator),
}

impl Outcome {
    /// What a value read out of `dropped` is, a proof erasure holds nothing of: the end of its block, since no run comes there.
    ///
    /// Of a type at one sort, what is read of a proof is a proof, which no walk reaches ([`Eraser::kept_operand`]). Where the facts of the arms around the read contradict, a type that is a proposition outside them may be data within them, and the same read is walked as a value. Where they do not contradict it is a defect.
    pub fn read_of_a_proof(
        context: &mut Reader,
        dropped: &curios_core::Term,
    ) -> Result<Self, Error> {
        assert!(
            unreached(context, dropped)?,
            "erase: a value is read of a proof, which erasure drops, where a run may come"
        );

        Ok(Self::Diverged(curios_anf::Terminator::Unreachable))
    }
}

/// How one item's erasure reads the erased form of another: by a name the other declares, at the sorts it is read at.
pub type Externals<'s> = &'s dyn Fn(&curios_core::Global, Sorts) -> Option<&'s ErasedItem>;

/// The names a fragment's identities were minted for, by identity: what a refusal of the erased verifier, which holds identities and debug names alone, names a member and a callee by. A function no statement names has none, and is shown by where it is written.
#[derive(Debug, Default)]
pub struct ErasedNames {
    pub values: BTreeMap<curios_anf::ValueId, curios_core::Mention>,
    pub functions: BTreeMap<curios_anf::FunctionId, curios_core::Mention>,
    /// Where each function written in place stands: a lambda no statement names, which the erased program names after its owner or by its identity, neither a name its reader can write.
    pub written: BTreeMap<curios_anf::FunctionId, curios_core::Extent>,
}

impl<'s> Eraser<'s> {
    /// A fresh erasure of the form at `sorts` of the item declaring `own`, reading other items' erased forms through `externals`. `withdrew` is whether judging the item withdrew a refused arm.
    pub fn over(
        externals: Externals<'s>,
        (own, sorts): (&[curios_core::Global], Sorts),
        withdrew: bool,
        syntax: SyntaxRegistry,
    ) -> Self {
        Self {
            builder: curios_anf::Builder::new(),
            environment: Environment::default(),
            externals,
            syntax,
            own: (own.to_vec(), sorts),
            withdrew,
            values: Vec::new(),
            functions: Vec::new(),
            owners: Vec::new(),
            pending_families: BTreeMap::new(),
            in_flight: BTreeSet::new(),
            readings: Readings::default(),
            hidden: Hidden::default(),
            extents: BTreeMap::new(),
            names: ErasedNames::default(),
        }
    }

    /// Close the fragment and hand the item's erased form over: the fragment verified with no entry, the recursion rule included, and of the environment the bindings of `declared`, the names the item declares.
    pub fn into_erased(self, declared: &[curios_core::Global]) -> Result<ErasedItem, Error> {
        let Self {
            builder,
            environment,
            values,
            functions,
            extents,
            names,
            ..
        } = self;
        let fragment = builder
            .into_fragment()
            .map_err(|error| Error::refused_by_verifier(error, &extents, &names))?;

        Ok(ErasedItem::new(
            fragment,
            environment.exporting(declared),
            values,
            functions,
        ))
    }

    /// The erased form at `name`'s sorts of the item declaring `name`, where another item does.
    pub fn declaring(&self, (name, sorts): AtSorts) -> Option<&'s ErasedItem> {
        (self.externals)(&name, sorts)
    }

    /// `name` at `sorts` as this fragment names it: one the item declares, at the sorts this form is read at, is the item's own, at none.
    pub fn named(&self, name: curios_core::Global, sorts: Sorts) -> AtSorts {
        let (own, at) = &self.own;
        match sorts == *at && own.contains(&name) {
            true => (name, Sorts::NONE),
            false => (name, sorts),
        }
    }

    /// The sorts a declaration this fragment names at `sorts` is read at: the form's own, for one the item declares, named at none.
    pub fn read_at(&self, (name, sorts): AtSorts) -> Sorts {
        let (own, at) = &self.own;
        match sorts.is_none() && own.contains(&name) {
            true => *at,
            false => sorts,
        }
    }

    /// Bind `name`, which another item declares, as this fragment reads it: an erased binding as none, a constant as the constant, and a value or a function as an import, minted the first time the name is used.
    fn external(&mut self, name: &curios_core::Mention, sorts: Sorts) -> Option<curios_anf::Atom> {
        let curios_core::Mention::Declaration(global) = name else {
            return None;
        };
        let export = (self.externals)(global, sorts).and_then(|erased| erased.export(global))?;
        let hint = format!("{}{sorts}", global.faithful());
        let atom = match export {
            Export::Constant(constant) => {
                curios_anf::Atom::Constant(self.builder.constant(constant.clone()))
            }
            Export::Value => {
                self.values.push((*global, sorts));
                curios_anf::Atom::Value(self.builder.import_value(Some(hint)))
            }
            Export::Function { arity, interface } => {
                self.functions.push((*global, sorts));
                let function = self.builder.import_function(Some(hint), arity, interface);
                self.names.functions.insert(function, *name);
                curios_anf::Atom::Function(function)
            }
        };
        self.environment.bind_at(name, sorts, atom);

        Some(atom)
    }

    /// Run `erase` with the functions it reserves minted as `declaring` says, and hand back how far it took the count beside what it erased; with none given, it mints for whatever is being declared around it.
    pub fn minting<R>(
        &mut self,
        declaring: Option<curios_anf::Declaring>,
        erase: impl FnOnce(&mut Self) -> R,
    ) -> (R, Option<curios_anf::Declaring>) {
        let Some(declaring) = declaring else {
            return (erase(self), None);
        };
        let before = self.builder.declaring(declaring);
        let erased = erase(self);

        (erased, Some(self.builder.declaring(before)))
    }

    /// Erase `body` with `name` standing as the definition every function minted inside it descends from.
    pub fn with_owner<R>(&mut self, name: String, body: impl FnOnce(&mut Self) -> R) -> R {
        self.owners.push((name, 0));
        let result = body(self);
        self.owners.pop();
        result
    }

    /// A name for a function nothing else names.
    ///
    /// A lambda in argument position binds no statement, so `walk` has no hint to pass and the function it lifts to would print as a bare `~fN` — and its closure as a bare `$clsr/N`. The shared naming scheme (`documentation/design/tooling/a-printer-states-each-fact-once-where-it-is-bound.md`) spells an emitted name `kind/{uniquifier}$hint`, so an absent hint is a hole in it, and one a reader of a module dump or a profile pays for. The owner's own name qualified by which anonymous function this is fills it: `/sys/Handle/write/1`, and `/sys/Handle/write/1/1` one level in. The separator is `/` because `$` is reserved for the hint boundary itself.
    pub fn derived_hint(&mut self) -> Option<String> {
        let (owner, minted) = self.owners.last_mut()?;
        *minted += 1;
        Some(format!("{owner}/{minted}"))
    }

    /// Run `erase` over an operand the elaborator found where `hidden` says so, as whatever stands inside one is: what is walked for it is bound once ([`walk`](Self::walk)).
    pub fn in_hidden<R>(&mut self, hidden: bool, erase: impl FnOnce(&mut Self) -> R) -> R {
        let around = self.hidden.entered;
        self.hidden.entered = around || hidden;
        let erased = erase(self);
        self.hidden.entered = around;

        erased
    }

    /// Run `erase` over the block just opened, and take what it filed among the hidden arguments' operands out again: a block's values are in scope in it and in what it holds, and nowhere after it.
    pub fn in_block<R>(&mut self, erase: impl FnOnce(&mut Self) -> R) -> R {
        let around = std::mem::take(&mut self.hidden.filed);
        let erased = erase(self);
        for key in std::mem::replace(&mut self.hidden.filed, around) {
            self.hidden.operands.remove(&key);
        }

        erased
    }

    /// Run `erase` over the body of a function, with none of the operands bound around it: naming one would make the function a closure over it, for a value its body can bind.
    pub fn in_body<R>(&mut self, erase: impl FnOnce(&mut Self) -> R) -> R {
        let within = Hidden {
            entered: self.hidden.entered,
            ..Hidden::default()
        };
        let around = std::mem::replace(&mut self.hidden, within);
        let erased = erase(self);
        self.hidden = around;

        erased
    }

    /// Seal the innermost open block: a computed value returns, a divergence keeps its own terminator.
    pub fn seal(&mut self, outcome: Outcome) -> curios_anf::BlockId {
        match outcome {
            Outcome::Emitted(atom) => self
                .builder
                .seal_block(curios_anf::Terminator::Return(atom)),
            Outcome::Diverged(terminator) => self.builder.seal_block(terminator),
        }
    }

    /// Bind a compound right-hand side in the innermost open block (or as a top-level item) and hand back its result operand.
    pub fn bind(&mut self, hint: Option<&str>, rhs: curios_anf::Rhs) -> Outcome {
        let result = self.builder.let_value(hint.map(str::to_string), rhs);
        Outcome::Emitted(curios_anf::Atom::Value(result))
    }

    /// [`bind`](Self::bind) a right-hand side whose producer names no carrier, stating on the result what its type `type_` says of it.
    pub fn bind_stated(
        &mut self,
        context: &mut Reader,
        hint: Option<&str>,
        rhs: curios_anf::Rhs,
        type_: &curios_core::Term,
    ) -> Result<Outcome, Error> {
        assert!(
            !rhs.names_its_carrier(),
            "a carrier is stated only where the producer names none"
        );
        let result = self.builder.let_value(hint.map(str::to_string), rhs);
        self.state(context, result, type_)?;
        Ok(Outcome::Emitted(curios_anf::Atom::Value(result)))
    }

    /// State on `value`, a binder whose producer names no carrier, what its type `type_` says of it, where it says something.
    pub fn state(
        &mut self,
        context: &mut Reader,
        value: curios_anf::ValueId,
        type_: &curios_core::Term,
    ) -> Result<(), Error> {
        if let Some(shape) = binder_shape(self, context, type_)? {
            self.builder.state(value, shape);
        }
        Ok(())
    }

    /// The unit constant — the value of a retained-but-erased slot.
    pub fn unit(&mut self) -> curios_anf::Atom {
        curios_anf::Atom::Constant(self.builder.constant(curios_anf::Constant::Unit))
    }

    /// Erase each value against its telescope domain under `mask`, opening the telescope with the un-erased value so later dependent domains stay correct. Erasable slots are dropped entirely; kept slots erase through [`kept_operand`](Self::kept_operand).
    ///
    /// A slot under a mark is a hidden argument ([`in_hidden`](Self::in_hidden)).
    ///
    /// The one walk that consumes a mask: of a structure's fields and a constructor's payload, by the declaration's own signature, read once where its row is registered, and of an anonymous tuple's members, by its type ([`Eraser::tuple_mask`]).
    pub fn masked_fields<B: Bound>(
        &mut self,
        context: &mut Reader,
        mask: &[bool],
        telescope: curios_core::Telescope<B>,
        values: &[curios_core::Term],
    ) -> Result<Result<Vec<curios_anf::Atom>, Outcome>, Error> {
        let mut atoms = Vec::with_capacity(values.len());
        let mut cursor = telescope.cursor();
        for (index, value) in values.iter().enumerate() {
            // Only a kept slot reads its domain, so an erased one steps past without opening it.
            if !mask[index] {
                let curios_core::Entry {
                    mark,
                    domain: type_,
                    ..
                } = cursor.entry().expect("erase: arity checked by elaborate");
                let operand = self.in_hidden(mark != Plicity::Explicit, |eraser| {
                    eraser.kept_operand(context, value, &type_, None)
                })?;
                match operand {
                    Outcome::Emitted(atom) => atoms.push(atom),
                    diverged => return Ok(Err(diverged)),
                }
            }
            cursor.advance(value.clone());
        }
        Ok(Ok(atoms))
    }

    /// Erase each value into a slot of its own, against its telescope domain: the arguments of an application, whose callee has a parameter for each binder whatever its domain is read as.
    pub fn slots<B: Bound>(
        &mut self,
        context: &mut Reader,
        telescope: curios_core::Telescope<B>,
        values: &[curios_core::Term],
    ) -> Result<Result<Vec<curios_anf::Atom>, Outcome>, Error> {
        self.masked_fields(context, &vec![false; values.len()], telescope, values)
    }

    /// Erase one expression to an operand. `expected` is the type the expression was checked against, consumed where a runtime shape must be read off it; `hint` names the statement when this expression binds one.
    ///
    /// **Inside a hidden argument, a term is bound once.** The elaborator fills one with the value unification or resolution found, a graph whose tree can double with every call, so an operand in scope that was walked for the same term at the same type is named again. Anywhere else a term is bound where it stands, however many times it was written: two values written apart stay two, which a write in place may rest on.
    pub fn walk(
        &mut self,
        context: &mut Reader,
        term: &curios_core::Term,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        if !self.hidden.entered {
            return self.walk_located(context, term, expected, hint);
        }
        let key = Keyed::new((term.clone(), expected.clone()));
        if let Some(&operand) = self.hidden.operands.get(&key) {
            return Ok(Outcome::Emitted(operand));
        }
        let outcome = self.walk_located(context, term, expected, hint)?;
        if let Outcome::Emitted(operand) = &outcome {
            self.hidden.operands.insert(key.clone(), *operand);
            self.hidden.filed.push(key);
        }

        Ok(outcome)
    }

    /// [`walk`](Self::walk) one occurrence, an error of it placed where the term stands.
    fn walk_located(
        &mut self,
        context: &mut Reader,
        term: &curios_core::Term,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        // With room to recurse: an operand is walked inside the expression that holds it, so a nesting of calls is a nesting of walks.
        let result = recurse(|| self.walk_subterm(context, term, expected, hint));
        // Attach this term's extent to any error from erasing it.
        match term.extent() {
            Some(extent) => result.map_err(|error| error.at(extent)),
            None => result,
        }
    }

    fn walk_subterm(
        &mut self,
        context: &mut Reader,
        term: &curios_core::Term,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        match &**term {
            curios_core::Subterm::Intrinsic(intrinsic) => {
                self.erase_intrinsic(context, intrinsic, hint)
            }
            // A type is held by a slot its stand-in fills ([`Eraser::kept_operand`]).
            curios_core::Subterm::Sort(_)
            | curios_core::Subterm::FuncType(_)
            | curios_core::Subterm::TupleType(_)
            | curios_core::Subterm::InductType(_)
            | curios_core::Subterm::StructType(_) => {
                unreachable!("erase: a type walked where a value is held")
            }
            // An instance is its head at the sorts it states: a level carries nothing at run time, and a declaration that leaves sorts open is bound at each of them apart.
            curios_core::Subterm::Instance(instance) => Ok(self.erase_name(
                &curios_core::Mention::Declaration(instance.name),
                Sorts::of(&instance.universes.qualities),
            )),
            curios_core::Subterm::Var(var) => match var.as_free() {
                Some(free) => Ok(self.erase_name(&curios_core::Mention::Local(*free), Sorts::NONE)),
                None => unreachable!("a bound index survived certification into erasure"),
            },
            curios_core::Subterm::Let(binding) => self.erase_let(context, binding, expected, hint),
            curios_core::Subterm::Match(m) => self.erase_match(context, m, hint),
            curios_core::Subterm::Variant(variant) => self.erase_variant(context, variant, hint),
            curios_core::Subterm::Struct(value) => self.erase_struct(context, value, hint),
            curios_core::Subterm::Tuple(tuple) => self.erase_tuple(context, tuple, expected, hint),
            curios_core::Subterm::Proj(proj) => self.erase_proj(context, proj, expected, hint),
            curios_core::Subterm::Func(func) => {
                self.erase_func(context, func, term.extent(), expected, hint)
            }
            curios_core::Subterm::Apply(apply) => self.erase_apply(context, apply, expected, hint),
            // Erasure runs downstream of zonking and elaboration.
            curios_core::Subterm::Metavar(_) => {
                unreachable!("metavariable survived zonking into erasure")
            }
        }
    }

    /// The operand `name`, read at `sorts`, is bound to: a binder's or one the item declares, and otherwise what another item binds it to, imported the first time it is read.
    fn erase_name(&mut self, name: &curios_core::Mention, sorts: Sorts) -> Outcome {
        let sorts = match name {
            curios_core::Mention::Declaration(global) => self.named(*global, sorts).1,
            curios_core::Mention::Local(_) => sorts,
        };
        let atom = match self.environment.lookup(name, sorts) {
            Some(atom) => atom,
            None => self
                .external(name, sorts)
                .unwrap_or_else(|| unreachable!("erase: unbound name {name:?}{sorts}")),
        };

        Outcome::Emitted(atom)
    }

    /// Erase a let block: its bindings ([`bind_let`](Self::bind_let)), then the tail.
    fn erase_let(
        &mut self,
        context: &mut Reader,
        binding: &curios_core::Let,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        context.scoped(|context| {
            let tail = match self.bind_let(context, binding)? {
                Ok(tail) => tail,
                Err(diverged) => return Ok(diverged),
            };

            self.walk(context, &tail, expected, hint)
        })
    }

    /// Bind a let block's values in the caller's scope, in written order, and hand its tail back opened at them: each is erased once (the operand law), defined in the Core context so dependent types reduce through it, and mapped to its operand.
    pub fn bind_let(
        &mut self,
        context: &mut Reader,
        binding: &curios_core::Let,
    ) -> Result<Result<curios_core::Term, Outcome>, Error> {
        let mut label_terms = Vec::<curios_core::Term>::with_capacity(binding.bindings().len());

        for (index, local) in binding.bindings().iter().enumerate() {
            let (type_, value) = {
                let refs = label_terms.iter().collect::<Vec<_>>();
                (
                    local.type_().instantiate(&refs),
                    local.value().instantiate(&refs),
                )
            };

            // The arena identity uniquifies by index, so the hint stays the source label as it was written; the fresh name is only the Core context's key.
            let label = binding.tail().hint_iter().nth(index).flatten();
            let hint = label.map(str::to_string);
            let name = context.fresh(label);
            // A binding is a kept slot: a value is erased once and bound, and a proof or a type is bound to its stand-in without being computed (see `kept_operand`). `let _ = /std/Proc/exit(3); …` is neither — an exit is an `Io`, a description, which is built here and performed only where it is bound into the program.
            let atom = match self.kept_operand(context, &value, &type_, hint.as_deref())? {
                Outcome::Emitted(atom) => atom,
                diverged => return Ok(Err(diverged)),
            };
            context.bind(&name, &type_, &value);
            self.environment.bind(name, atom);
            label_terms.push(curios_core::Term::free_var(&name));
        }

        Ok(Ok(binding
            .tail()
            .open(&label_terms.iter().collect::<Vec<_>>())))
    }
}
