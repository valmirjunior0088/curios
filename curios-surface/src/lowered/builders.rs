//! Construction conveniences for the lowered term: what the surface lowering and the elaborator build one with beyond Core's shapes, which [`Build`] builds for it as for Core's term — each transient, a registered call, a string literal's expansion.
//!
//! No judgment calls one: a lowered term is what elaboration reads, and Core is what it hands on.

use {
    crate::{
        Ascribed, Bang, ConceptMethod, FieldLabel, HoleKey, Lowered, LoweredInfix, LoweredNumLit,
        LoweredSort, Matrix, Method, Node, Numeral, ProofSyntax, StringSyntax, StructEntry,
        SyntaxName, Transient, WrittenField, WrittenProj, WrittenStruct, WrittenTuple,
    },
    curios_common::{InfixOp, recurse},
    curios_core::{Build, Declared, Extent, Func, Global, Intrinsic, Subterm},
    curios_num::Binary,
    std::collections::BTreeSet,
};

/// A registered function or constructor, written and applied — the absolute core identity a registry slot denotes, so privacy is no obstacle: these are already-resolved core references, not surface names, whose instance elaboration chooses.
pub fn syn_call(name: SyntaxName, args: impl IntoIterator<Item = Lowered>) -> Lowered {
    Lowered::apply(
        Lowered::written(Global::Authored(name.authored())),
        args.into_iter().collect::<Vec<_>>(),
    )
}

/// The lowered expansion of a string literal: the `/std/Str` struct over the packed bytes, its `Valid` field closed by the one inhabitant of `True`, built from the [`StringSyntax`] and [`ProofSyntax`] slots alone. Owned here so the surface lowering, the synthesized test tail and the derivations expand a literal identically.
///
/// `Valid` is decided, so the literal's bytes certify themselves: `True/qed()` checks against `Valid(b)` by running the scan over `b` in both checkers, and the term the compiler writes is the same whatever the literal's length or content. How the library proves validity is the library's; nothing here knows the scan.
pub fn str_literal(string: &StringSyntax, proof: &ProofSyntax, bytes: &[u8]) -> Lowered {
    let packed = Lowered::intrinsic(Intrinsic::Bytes(Binary::from_bytes(bytes.to_vec())));
    let valid = syn_call(proof.true_qed, []);

    Lowered::struct_(
        Global::Authored(string.string.authored()),
        Vec::<Lowered>::new(),
        [packed, valid],
    )
}

/// The forms only lowering writes, and what is read of a term as it is written.
impl Lowered {
    /// `inner` with `extent` attached — innermost wins if `inner` already carries one, per [`Lowered::with_extent`].
    pub fn placed<T: Into<Lowered>>(extent: Extent, inner: T) -> Self {
        inner.into().with_extent(extent)
    }

    /// The declaration `name` as it is written, before elaboration chooses its instance ([`Transient::Name`]).
    pub fn written(name: Global) -> Self {
        Self::from(Transient::Name(name))
    }

    /// The method at field `field` of the concept `concept`, named by its path ([`Transient::Method`]).
    pub fn method(concept: Global, field: impl Into<String>) -> Self {
        Self::from(Transient::Method(Method {
            concept,
            field: field.into(),
        }))
    }

    /// The method a registry slot names, as the compiler writes a call of it: a program's `execute`, a `!`'s `bind`, an embedding's `lift`, a derived body's methods. It stands nowhere, being no name a text writes, and a call of it is known by that for one nobody wrote.
    pub fn registered_method(field: ConceptMethod) -> Self {
        Self::from(Transient::Method(Method::from(field)))
    }

    /// A written projection `head.position` ([`WrittenProj`]), counted over the plain fields of the head's type; elaboration resolves it to that field's slot and rebuilds it as [`Build::proj`] or [`Build::proj_struct`].
    pub fn proj_position<H: Into<Lowered>>(head: H, position: usize) -> Self {
        Self::from(Transient::Proj(WrittenProj {
            head: head.into(),
            field: WrittenField::Position(position),
        }))
    }

    /// A labelled projection `head.label` ([`WrittenProj`]); elaboration resolves the label against the head's type and rebuilds it as [`Build::proj`] or [`Build::proj_struct`].
    pub fn proj_label<H: Into<Lowered>, L: Into<FieldLabel>>(head: H, label: L) -> Self {
        Self::from(Transient::Proj(WrittenProj {
            head: head.into(),
            field: WrittenField::Label(label.into()),
        }))
    }

    /// An unresolved infix application ([`LoweredInfix`]), consumed by `elaborate_infix`.
    pub fn infix(op: InfixOp, left: Lowered, right: Lowered) -> Self {
        Self::from(Transient::Infix(LoweredInfix { op, left, right }))
    }

    /// A postfix `!` sequencing site ([`Bang`]), consumed by `elaborate_bang`. `action` is the sequenced description; `continuation` is the hoisted rest of the region as an ordinary one-parameter function.
    pub fn bang(action: Lowered, continuation: Lowered) -> Self {
        Self::from(Transient::Bang(Bang {
            action,
            continuation,
        }))
    }

    /// A term stated at a type ([`Ascribed`]), consumed by `elaborate_ascribed`, which leaves the term.
    pub fn ascribed(term: Lowered, type_: Lowered) -> Self {
        Self::from(Transient::Ascribed(Ascribed { term, type_ }))
    }

    /// The body of a derived witness ([`Transient::Derive`]), consumed by `elaborate_derive` against the concept application it is checked at.
    pub fn derive() -> Self {
        Self::from(Transient::Derive)
    }

    /// A hole lowering writes ([`Transient::Hole`]), its metavariable minted where its declaration's attempt opens.
    pub fn lowered_hole(key: HoleKey) -> Self {
        Self::from(Transient::Hole(key))
    }

    /// A goal `?` lowering writes ([`Transient::Goal`]), its metavariable minted where its declaration's attempt opens.
    pub fn lowered_goal(key: HoleKey) -> Self {
        Self::from(Transient::Goal(key))
    }

    /// A sort lowering writes ([`Transient::Sort`]), its level and quality minted where its declaration's attempt opens.
    pub fn lowered_sort(sort: LoweredSort) -> Self {
        Self::from(Transient::Sort(sort))
    }

    /// A match as it is written ([`Transient::Matrix`]), consumed by `elaborate_matrix`, which compiles its patterns.
    pub fn matrix(matrix: Matrix) -> Self {
        Self::from(Transient::Matrix(matrix))
    }

    /// A polymorphic numeral ([`LoweredNumLit::Number`]), resolved to its carrier by `elaborate_num_lit`.
    pub fn num_lit(numeral: Numeral) -> Self {
        Self::from(Transient::NumLit(LoweredNumLit::Number(numeral)))
    }

    /// A character-spelled polymorphic literal ([`LoweredNumLit::Character`]), defaulting to `/std/Char`.
    pub fn num_lit_char(character: char) -> Self {
        Self::from(Transient::NumLit(LoweredNumLit::Character(character)))
    }

    /// A struct literal as written ([`WrittenStruct`]): its spread's base where it has one, then each entry with the value it writes; elaboration meets them with the declared fields and rebuilds the [`Struct`](curios_core::Struct) in full. A literal of unlabeled plain entries stays written, where `tuple_named` drops to the normal form: a [`Struct`](curios_core::Struct) holds every slot, and a written literal leaves the hidden ones out.
    pub fn struct_written<I, P, J, T>(
        name: Global,
        params: I,
        spread: Option<Lowered>,
        entries: J,
    ) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Lowered>,
        J: IntoIterator<Item = (StructEntry, T)>,
        T: Into<Lowered>,
    {
        Self::from(Transient::Struct(WrittenStruct {
            name,
            params: params.into_iter().map(|param| param.into()).collect(),
            spread,
            entries: entries
                .into_iter()
                .map(|(entry, term)| (entry, term.into()))
                .collect(),
        }))
    }

    /// A tuple literal with the field names it was written with: a [`WrittenTuple`] where one is, which elaboration checks against the expected tuple type's labels and rebuilds without them, and otherwise the [`Build::tuple`] it already is, so syntactic equality never splits on how the literal was spelled.
    pub fn tuple_named<I, T>(fields: I) -> Self
    where
        I: IntoIterator<Item = (Option<String>, T)>,
        T: Into<Lowered>,
    {
        let (names, fields): (Vec<_>, Vec<_>) = fields
            .into_iter()
            .map(|(name, term)| (name, term.into()))
            .unzip();

        match names.iter().all(Option::is_none) {
            true => Self::tuple(fields),
            false => Self::from(Transient::Tuple(WrittenTuple { fields, names })),
        }
    }

    /// Return the declaration a direct type-family alias's head names, as it is written.
    ///
    /// The declared type must declare a type as written ([`Declared::defined`]): a sort past function-type telescopes alone. The body is then peeled through function literals, the `let`s it opens with and application spines, again structurally and without reduction or substitution. A computed head and a local one name no declaration, and an aliased universe annotation declares no type.
    pub fn direct_type_alias_target(&self, declared_type: &Lowered) -> Option<Global> {
        matches!(Declared::defined(declared_type), Declared::Type)
            .then(|| self.answer().headed())
            .flatten()
            .map(|(name, _)| name)
    }

    /// Whether this alias writes whatever the declaration that heads it does: its name alone, or applied to parameters of the alias's own, each once, in any order. `Flip(A, B) => Pair(B, A)` does, and `Zero => Tag(0)` writes one.
    pub fn reaches_all_of_its_target(&self) -> bool {
        // A family named one parameter at a time takes them in functions nested in one another. A `let` is no parameter, so none is looked past.
        let mut answer = self;
        while let Node::Core(Subterm::Func(Func { telescope, .. })) = &**answer {
            answer = telescope.terminal();
        }
        match &**answer {
            Node::Transient(Transient::Name(_)) => true,
            Node::Core(Subterm::Apply(apply)) => {
                let mut met = BTreeSet::new();
                matches!(&*apply.head, Node::Transient(Transient::Name(_)))
                    && apply.params().all(|param| {
                        matches!(&**param, Node::Core(Subterm::Var(var))
                            if var.as_bound().is_some_and(|index| met.insert(index)))
                    })
            }
            _ => false,
        }
    }

    /// The declaration that heads this term, by its name alone or applied, with what it is applied to: `None` where no declaration does.
    fn headed(&self) -> Option<(Global, Vec<&Lowered>)> {
        let mut term = self;
        let mut arguments = Vec::new();
        loop {
            match &**term {
                Node::Core(Subterm::Apply(apply)) => {
                    arguments.extend(apply.params());
                    term = &apply.head;
                }
                Node::Transient(Transient::Name(name)) => return Some((*name, arguments)),
                _ => return None,
            }
        }
    }

    /// The terms a type is written of beside the declaration that heads it, where this value is one: what it answers under its parameters, each arm's answer where a `match` gives it, and what the `let`s on the way hold, each read the same way. The declaration that heads what it answers outright is what the type stands for ([`Lowered::direct_type_alias_target`]), and what that is applied to is written; one that heads an arm is written itself. What a parameter or such a `let` is annotated with is none of them, nor what a `match` reads: who reads the type meets neither.
    pub fn written_of(&self) -> Vec<&Lowered> {
        let mut written = Vec::new();
        // Each term, beside whether what it answers is what the whole does.
        let mut pending = vec![(self, true)];
        while let Some((term, outright)) = pending.pop() {
            match &**term {
                Node::Core(Subterm::Func(Func { telescope, .. })) => {
                    pending.push((telescope.terminal(), outright));
                }
                Node::Core(Subterm::Let(block)) => {
                    pending.push((block.tail().body(), outright));
                    let held = block.bindings().iter().map(|binding| binding.value());
                    pending.extend(held.map(|value| (value, false)));
                }
                Node::Transient(Transient::Matrix(matrix)) => {
                    let alone = matrix.sole_row().is_some();
                    let answers = matrix.rows().map(|row| row.body().body());
                    pending.extend(answers.map(|answer| (answer, outright && alone)));
                }
                _ => match term.headed().filter(|_| outright) {
                    Some((_, arguments)) => written.extend(arguments),
                    None => written.push(term),
                },
            }
        }

        written
    }

    /// What this value answers, read as it is written: itself under its parameters and past the `let`s it opens with, those that take a pattern included.
    fn answer(&self) -> &Lowered {
        let mut term = self;
        loop {
            term = match &**term {
                Node::Core(Subterm::Func(Func { telescope, .. })) => telescope.terminal(),
                Node::Core(Subterm::Let(block)) => block.tail().body(),
                Node::Transient(Transient::Matrix(matrix)) => match matrix.sole_row() {
                    Some(row) => row.body().body(),
                    None => return term,
                },
                _ => return term,
            };
        }
    }

    /// Return the canonical target when this term is a straightforward transparent alias body: either a declaration's written name or its eta-expanded parameterized form `(xs) => Original(xs)`. The text-stage interface audit uses this after name resolution to follow an alias to the nominal whose representation it exposes; computed bodies are not classified as aliases.
    pub fn transparent_alias_target(&self) -> Option<Global> {
        match &**self {
            Node::Transient(Transient::Name(name)) => Some(*name),
            Node::Core(Subterm::Func(Func { telescope, .. })) => {
                // Read the eta-expansion under its binders instead of opening it: the parameters are exactly the innermost de Bruijn indices there, counting outwards, so the shape is decided without minting probe binders that would have to be proven not to collide with the body's own.
                let arity = telescope.len();
                let Node::Core(Subterm::Apply(apply)) = &**telescope.terminal() else {
                    return None;
                };
                let eta = apply.arguments.len() == arity
                    && apply.params().enumerate().all(|(index, param)| {
                        matches!(&**param, Node::Core(Subterm::Var(var)) if var.as_bound() == Some(arity - 1 - index))
                    });

                eta.then(|| match &*apply.head {
                    Node::Transient(Transient::Name(target)) => Some(*target),
                    _ => None,
                })
                .flatten()
            }
            _ => None,
        }
    }

    /// Whether a `derive` occurs in this term: the mark of a derived witness body, which will reference its derivation's vocabulary without spelling it. The lowering's unused-declaration lint learns the references from the transient, since no variable carries them before elaboration writes the body.
    pub fn has_derive(&self) -> bool {
        match &**self {
            Node::Transient(Transient::Derive) => true,
            _ => recurse(|| self.any_child_term(&mut |child| child.has_derive())),
        }
    }
}
