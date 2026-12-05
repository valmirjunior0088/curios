//! Construction conveniences for the representation: the constructors the surface lowering and the elaborator build terms with, and that no judgment ever calls.
//!
//! They live beside the representation because both of those stages build terms and neither owns what a term is. Kept in the elaborator, they would make `curios-module` depend on all of it for a handful of constructors. They admit nothing, so they are here on the terms `print` is: compiled with the representation, never run by a judgment.

use {
    super::{
        Apply, Ascribed, Bang, Declared, Func, Global, HoleKey, Infix, Intrinsic, Level,
        LoweredSort, Matrix, NumLit, Numeral, StructEntry, StructType, Subterm, Term, Transient,
        Universes, WrittenStruct, WrittenTuple,
    },
    curios_common::{InfixOp, ProofSyntax, StringSyntax, SyntaxName},
    curios_num::Binary,
};

/// A registered function or constructor, written and applied — the absolute core identity a registry slot denotes, so privacy is no obstacle: these are already-resolved core references, not surface names, whose instance elaboration chooses.
pub fn syn_call(name: SyntaxName, args: impl IntoIterator<Item = Term>) -> Term {
    Term::apply(
        Term::written(Global::Authored(name.qualifier())),
        args.into_iter().collect::<Vec<_>>(),
    )
}

/// The Core expansion of a string literal: the `/std/Str` struct over the packed bytes, its `Valid` field closed by the one inhabitant of `True`, built from the [`StringSyntax`] and [`ProofSyntax`] slots alone. Owned here so the surface lowering, the synthesized test tail and the derivations expand a literal identically.
///
/// `Valid` is decided, so the literal's bytes certify themselves: `True/qed()` checks against `Valid(b)` by running the scan over `b` in both checkers, and the term the compiler writes is the same whatever the literal's length or content. How the library proves validity is the library's; nothing here knows the scan.
pub fn str_literal(string: &StringSyntax, proof: &ProofSyntax, bytes: &[u8]) -> Term {
    let packed = Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(bytes.to_vec())));
    let valid = syn_call(proof.true_qed, []);

    Term::struct_(
        Global::Authored(string.string.qualifier()),
        Vec::<Term>::new(),
        [packed, valid],
    )
}

/// Constructors for [`Term`] shapes no judgment ever builds.
impl Term {
    /// Return the declaration a direct type-family alias's head names, as it is written.
    ///
    /// The declared type must declare a type as written ([`Declared::defined`]): a sort past function-type telescopes alone, as lowering writes one or as elaboration minted its level. The body is then peeled through function literals and application spines, again structurally and without reduction or substitution. Computed heads, local heads, and aliased universe annotations are deliberately excluded.
    pub fn direct_type_alias_target(&self, declared_type: &Term) -> Option<Global> {
        fn application_head(term: &Term) -> Option<Global> {
            match &**term {
                Subterm::Apply(Apply { head, .. }) => application_head(head),
                Subterm::Transient(Transient::Name(name)) => Some(*name),
                _ => None,
            }
        }

        fn direct_head(term: &Term) -> Option<Global> {
            match &**term {
                Subterm::Func(Func { telescope, .. }) => direct_head(telescope.terminal()),
                _ => application_head(term),
            }
        }

        matches!(Declared::defined(declared_type), Declared::Type)
            .then(|| direct_head(self))
            .flatten()
    }

    /// An unresolved infix application ([`Infix`]) — elaboration-transient, consumed by `elaborate_infix`.
    pub fn infix(op: InfixOp, left: Term, right: Term) -> Self {
        Self::from(Subterm::Transient(Transient::Infix(Infix {
            op,
            left,
            right,
        })))
    }

    /// A postfix `!` sequencing site ([`Bang`]) — elaboration-transient, consumed by `elaborate_bang`. `action` is the sequenced description; `continuation` is the hoisted rest of the region as an ordinary one-parameter function.
    pub fn bang(action: Term, continuation: Term) -> Self {
        Self::from(Subterm::Transient(Transient::Bang(Bang {
            action,
            continuation,
        })))
    }

    /// A term stated at a type ([`Ascribed`]) — elaboration-transient, consumed by `elaborate_ascribed`, which leaves the term.
    pub fn ascribed(term: Term, type_: Term) -> Self {
        Self::from(Subterm::Transient(Transient::Ascribed(Ascribed {
            term,
            type_,
        })))
    }

    /// The body of a derived witness ([`Transient::Derive`]) — elaboration-transient, consumed by `elaborate_derive` against the concept application it is checked at.
    pub fn derive() -> Self {
        Self::from(Subterm::Transient(Transient::Derive))
    }

    /// A hole lowering writes ([`Transient::Hole`]) — elaboration-transient, its metavariable minted where its declaration's attempt opens.
    pub fn lowered_hole(key: HoleKey) -> Self {
        Self::from(Subterm::Transient(Transient::Hole(key)))
    }

    /// A goal `?` lowering writes ([`Transient::Goal`]) — elaboration-transient, its metavariable minted where its declaration's attempt opens.
    pub fn lowered_goal(key: HoleKey) -> Self {
        Self::from(Subterm::Transient(Transient::Goal(key)))
    }

    /// A sort lowering writes ([`Transient::Sort`]) — elaboration-transient, its level and quality minted where its declaration's attempt opens.
    pub fn lowered_sort(sort: LoweredSort) -> Self {
        Self::from(Subterm::Transient(Transient::Sort(sort)))
    }

    /// A match as it is written ([`Transient::Matrix`]) — elaboration-transient, consumed by `elaborate_matrix`, which compiles its patterns.
    pub fn matrix(matrix: Matrix) -> Self {
        Self::from(Subterm::Transient(Transient::Matrix(matrix)))
    }

    /// A polymorphic numeric literal ([`NumLit`]) — elaboration-transient, resolved to a concrete `Nat`/`Int`/`Flt` intrinsic by `elaborate_num_lit`.
    pub fn num_lit(numeral: Numeral) -> Self {
        Self::from(Subterm::Transient(Transient::NumLit(NumLit::Number(
            numeral,
        ))))
    }

    /// A character-spelled polymorphic literal ([`NumLit::Character`]) — elaboration-transient like the numeral form, defaulting to `/std/Char`.
    pub fn num_lit_char(character: char) -> Self {
        Self::from(Subterm::Transient(Transient::NumLit(NumLit::Character(
            character,
        ))))
    }

    /// A struct literal as written ([`WrittenStruct`]): its spread's base where it has one, then each entry with the value it writes; elaboration meets them with the declared fields and rebuilds the [`Struct`](crate::Struct) in full. A literal of unlabeled plain entries stays written, where `tuple_named` drops to the normal form: a [`Struct`](crate::Struct) holds every slot, and a written literal leaves the hidden ones out.
    pub fn struct_written<I, P, J, T>(
        name: Global,
        params: I,
        spread: Option<Term>,
        entries: J,
    ) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Term>,
        J: IntoIterator<Item = (StructEntry, T)>,
        T: Into<Term>,
    {
        Self::from(Subterm::Transient(Transient::Struct(WrittenStruct {
            name,
            params: params.into_iter().map(|p| p.into()).collect(),
            spread,
            entries: entries
                .into_iter()
                .map(|(entry, term)| (entry, term.into()))
                .collect(),
        })))
    }

    /// Build a [`StructType`] normal form — what the generated type-former's body reduces to. Users never write one directly; see the type's docs.
    pub fn struct_type<I, P>(name: Global, params: I) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Term>,
    {
        Self::struct_type_at(name, Vec::<Level>::new(), params)
    }

    pub fn struct_type_at<I, P>(name: Global, universes: impl Into<Universes>, params: I) -> Self
    where
        I: IntoIterator<Item = P>,
        P: Into<Term>,
    {
        Self::from(Subterm::StructType(StructType {
            name,
            universes: universes.into(),
            params: params.into_iter().map(|p| p.into()).collect(),
        }))
    }

    /// A tuple literal with the field names it was written with: a [`WrittenTuple`] where one is, which elaboration checks against the expected tuple type's labels and rebuilds without them, and otherwise the [`Term::tuple`] it already is, so syntactic equality never splits on how the literal was spelled.
    pub fn tuple_named<I, T>(fields: I) -> Self
    where
        I: IntoIterator<Item = (Option<String>, T)>,
        T: Into<Term>,
    {
        let (names, fields): (Vec<_>, Vec<_>) = fields
            .into_iter()
            .map(|(name, term)| (name, term.into()))
            .unzip();

        match names.iter().all(Option::is_none) {
            true => Self::tuple(fields),
            false => Self::from(Subterm::Transient(Transient::Tuple(WrittenTuple {
                fields,
                names,
            }))),
        }
    }
}
