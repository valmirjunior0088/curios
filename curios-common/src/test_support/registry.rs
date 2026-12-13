//! The registry of compiler-known names a suite beneath `curios-prelude` builds a checker or a lowering with, standing in for the one `curios-module` fills: that crate is above the checkers, which is why each is handed its registry.

use crate::{
    CharacterSyntax, CmpDerivation, ConceptField, ConjunctionSyntax, DerivationSyntax,
    EntailmentSyntax, EqlLaws, EqlSyntax, EqualitySyntax, HashDerivation, IntegerSyntax,
    KeyDerivation, LiftSyntax, MonadSyntax, NumberSyntax, OperatorSyntax, OptionSyntax,
    OrdDerivation, OrdLaws, OrderedRingSyntax, OrderedSemiringSyntax, ProgramSyntax, ProofSyntax,
    ReportSyntax, RingSyntax, RootSyntax, SemiringSyntax, SpellDerivation, StringSyntax,
    SyntaxName, SyntaxRegistry, TestSyntax,
};

const fn name(segments: &'static [&'static str]) -> SyntaxName {
    SyntaxName::new(segments)
}

const fn field(segments: &'static [&'static str], label: &'static str) -> ConceptField {
    ConceptField {
        concept: name(segments),
        field: label,
    }
}

/// A stand-in: no test resolves one of these names but where it declares them itself, as the lowering's suites do, so a spelling is load-bearing there alone, and production compilation never reads it.
pub const SYNTAX: SyntaxRegistry = SyntaxRegistry {
    roots: RootSyntax {
        sys: "sys",
        std: "std",
        test: "test",
    },
    option: OptionSyntax {
        family: name(&["sys", "Option"]),
        some: name(&["sys", "Option", "some"]),
        none: name(&["sys", "Option", "none"]),
    },
    monad: MonadSyntax {
        bind: field(&["std", "ops", "Monad"], "bind"),
    },
    lift: LiftSyntax {
        lift: field(&["std", "Lift"], "lift"),
    },
    operator: OperatorSyntax {
        add: field(&["std", "Add"], "add"),
        sub: field(&["std", "Subtract"], "sub"),
        mul: field(&["std", "Multiply"], "mul"),
        div: field(&["std", "Divide"], "div"),
        rem: field(&["std", "Remainder"], "rem"),
        lt: field(&["std", "Compare"], "lt"),
        le: field(&["std", "Compare"], "le"),
        and: field(&["std", "And"], "and"),
        or: field(&["std", "Or"], "or"),
    },
    eql: EqlSyntax {
        eql: field(&["std", "Equal", "Equal"], "eql"),
        lawful: EqlLaws {
            eq: field(&["std", "Equal", "Lawful"], "eq"),
            refl: field(&["std", "Equal", "Lawful"], "refl"),
        },
    },
    number: NumberSyntax {
        number: field(&["std", "Number"], "number"),
    },
    character: CharacterSyntax {
        character: name(&["std", "Char", "Char"]),
    },
    string: StringSyntax {
        string: name(&["std", "Str", "Str"]),
    },
    proof: ProofSyntax {
        true_qed: name(&["std", "Bool", "True", "qed"]),
        true_type: name(&["std", "Bool", "True"]),
        false_type: name(&["std", "Bool", "False"]),
        holds: name(&["std", "Bool", "Holds"]),
    },
    equality: EqualitySyntax {
        family: name(&["std", "Eq", "Eq"]),
        refl: name(&["std", "Eq", "Eq", "refl"]),
        sym: name(&["std", "Eq", "sym"]),
        trans: name(&["std", "Eq", "trans"]),
        cong: name(&["std", "Eq", "cong"]),
        cong2: name(&["std", "Eq", "cong2"]),
        subst: name(&["std", "Eq", "subst"]),
    },
    conjunction: ConjunctionSyntax {
        first: name(&["std", "Bool", "and", "first"]),
        second: name(&["std", "Bool", "and", "second"]),
        both: name(&["std", "Bool", "and", "both"]),
    },
    test: TestSyntax {
        test_type: name(&["std", "Test", "Test"]),
        main: name(&["test", "main"]),
    },
    program: ProgramSyntax {
        execute: field(&["std", "Program"], "execute"),
    },
    report: ReportSyntax {
        try_type: name(&["std", "Try"]),
        try_run: name(&["std", "Try", "run"]),
        str_concat: name(&["std", "Str", "concat"]),
        fmt_render: name(&["std", "Fmt", "render"]),
        result_type: name(&["std", "Result"]),
    },
    // These spellings are load-bearing for the lowering's `unused_declaration` suite, which declares them as source and asserts the references that follow: a row whose concept does not match what the source declares yields no vocabulary at all, and that suite is what says so.
    derivations: DerivationSyntax {
        spell: SpellDerivation {
            spell: field(&["std", "Spell", "Spell"], "spell"),
            call: name(&["std", "Spell", "call"]),
            record: name(&["std", "Spell", "record"]),
            hidden: name(&["std", "Spell", "hidden"]),
        },
        cmp: CmpDerivation {
            lt: field(&["std", "ops", "Cmp"], "lt"),
            is_lt: name(&["std", "Ordering", "is_lt"]),
            is_le: name(&["std", "Ordering", "is_le"]),
        },
        ord: OrdDerivation {
            ord: field(&["std", "ops", "Ord", "Ord"], "ord"),
            by_tag: name(&["std", "ops", "Ord", "by_tag", "by_tag"]),
            lt: name(&["std", "Ordering", "Ordering", "lt"]),
            eq: name(&["std", "Ordering", "Ordering", "eq"]),
            gt: name(&["std", "Ordering", "Ordering", "gt"]),
            laws: OrdLaws {
                flips: field(&["std", "ops", "Ord", "Lawful"], "flips"),
                eq: field(&["std", "ops", "Ord", "Lawful"], "eq"),
                chains: name(&["std", "ops", "Ord", "chains"]),
                then_flips: name(&["std", "Ordering", "then", "flips"]),
                then_first: name(&["std", "Ordering", "then", "first"]),
                then_second: name(&["std", "Ordering", "then", "second"]),
                chains_then: name(&["std", "Ordering", "chains", "then"]),
                chains_le: name(&["std", "Ordering", "chains", "le"]),
                by_tag_flips: name(&["std", "ops", "Ord", "by_tag", "flips"]),
                by_tag_chains: name(&["std", "ops", "Ord", "by_tag", "chains"]),
                by_tag_tied: name(&["std", "ops", "Ord", "by_tag", "tied"]),
            },
        },
        hash: HashDerivation {
            hash: field(&["std", "Digest", "Digest"], "digest"),
            position: name(&["std", "Nat", "hash", "hash"]),
            delimited: name(&["std", "Digest", "delimited", "delimited"]),
        },
        key: KeyDerivation {
            mono: field(&["std", "Digest", "Key", "Key"], "mono"),
            then: name(&["std", "Digest", "Key", "then"]),
            last: name(&["std", "Digest", "Key", "last"]),
        },
    },
    entailment: EntailmentSyntax {
        or_first: name(&["std", "Bool", "or", "of_first"]),
        or_second: name(&["std", "Bool", "or", "of_second"]),
        prove: name(&["std", "prove"]),
        integer: IntegerSyntax {
            abs_of_non_neg: name(&["std", "Int", "abs", "of_non_neg"]),
            abs_of_neg: name(&["std", "Int", "abs", "of_neg"]),
            abs_at_least: name(&["std", "Int", "abs", "at_least"]),
            abs_at_least_negated: name(&["std", "Int", "abs", "at_least_negated"]),
        },
        semiring: SemiringSyntax {
            add_assoc: field(&["std", "Semiring"], "add_assoc"),
            add_left_comm: field(&["std", "Semiring"], "add_left_comm"),
            add_zero: field(&["std", "Semiring"], "add_zero"),
            add_zero_l: field(&["std", "Semiring"], "add_zero_l"),
            mul_assoc: field(&["std", "Semiring"], "mul_assoc"),
            mul_comm: field(&["std", "Semiring"], "mul_comm"),
            mul_left_comm: field(&["std", "Semiring"], "mul_left_comm"),
            mul_one: field(&["std", "Semiring"], "mul_one"),
            mul_zero: field(&["std", "Semiring"], "mul_zero"),
            distrib_l: field(&["std", "Semiring"], "distrib_l"),
            distrib_r: field(&["std", "Semiring"], "distrib_r"),
            interchange: field(&["std", "Semiring"], "interchange"),
        },
        ring: RingSyntax {
            sub_eq: field(&["std", "Ring"], "sub_eq"),
        },
        ordered_semiring: OrderedSemiringSyntax {
            le_add: field(&["std", "OrderedSemiring"], "le_add"),
            le_scale: field(&["std", "OrderedSemiring"], "le_scale"),
            le_mul: field(&["std", "OrderedSemiring"], "le_mul"),
            le_of_eq: field(&["std", "OrderedSemiring"], "le_of_eq"),
            le_of_not: field(&["std", "OrderedSemiring"], "le_of_not"),
            lt_of_le_ne: field(&["std", "OrderedSemiring"], "lt_of_le_ne"),
            le_of_lt: field(&["std", "OrderedSemiring"], "le_of_lt"),
            le_add_r: field(&["std", "OrderedSemiring"], "le_add_r"),
            le_add_mono_l: field(&["std", "OrderedSemiring"], "le_add_mono_l"),
            lt_add_mono_l: field(&["std", "OrderedSemiring"], "lt_add_mono_l"),
            sub_cancel: field(&["std", "OrderedSemiring"], "sub_cancel"),
            le_add_sub: field(&["std", "OrderedSemiring"], "le_add_sub"),
        },
        ordered_ring: OrderedRingSyntax {
            le_sub_nonneg: field(&["std", "OrderedRing"], "le_sub_nonneg"),
        },
    },
};
