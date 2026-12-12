//! Canonical compiler-known names, owned by the `/sys` and `/std` declarations this crate supplies, and by `/test`, the runner's half of a test program.

use curios_common::{
    CharacterSyntax, CmpDerivation, ConceptField, ConjunctionSyntax, DerivationSyntax,
    EntailmentSyntax, EqlLaws, EqlSyntax, EqualitySyntax, HashDerivation, IntegerSyntax,
    KeyDerivation, LiftSyntax, MonadSyntax, NumberSyntax, OperatorSyntax, OptionSyntax,
    OrdDerivation, OrdLaws, OrderedRingSyntax, OrderedSemiringSyntax, ProgramSyntax, ProofSyntax,
    ReportSyntax, RingSyntax, RootSyntax, SemiringSyntax, SpellDerivation, StringSyntax,
    SyntaxName, SyntaxRegistry, TestSyntax,
};

/// Each target is stated as its module segments, so no stage has to split a path back apart to learn where the name lives.
const fn name(segments: &'static [&'static str]) -> SyntaxName {
    SyntaxName::new(segments)
}

/// One concept method: the concept's segments, and the label of the field the elaborator projects out of its witness.
const fn field(segments: &'static [&'static str], label: &'static str) -> ConceptField {
    ConceptField {
        concept: name(segments),
        field: label,
    }
}

/// The word each root is mounted at, and the one spelling of each: every name below opens with one, and [`SYNTAX`]'s `roots` carries them to every reader asking where a root is — the prelude's build that mounts `/sys` and `/std`, the fold that compiles `/test` and the manifest's refusal of a package claiming it among them.
const SYS: &str = "sys";
const STD: &str = "std";
const TEST: &str = "test";

pub const SYNTAX: SyntaxRegistry = SyntaxRegistry {
    roots: RootSyntax {
        sys: SYS,
        std: STD,
        test: TEST,
    },
    option: OptionSyntax {
        family: name(&[SYS, "Option"]),
        some: name(&[SYS, "Option", "some"]),
        none: name(&[SYS, "Option", "none"]),
    },
    monad: MonadSyntax {
        bind: field(&[STD, "ops", "Monad", "Monad"], "bind"),
    },
    lift: LiftSyntax {
        lift: field(&[STD, "ops", "Monad", "Lift"], "lift"),
    },
    operator: OperatorSyntax {
        add: field(&[STD, "ops", "Add"], "add"),
        sub: field(&[STD, "ops", "Sub"], "sub"),
        mul: field(&[STD, "ops", "Mul"], "mul"),
        div: field(&[STD, "ops", "Div"], "div"),
        rem: field(&[STD, "ops", "Rem"], "rem"),
        lt: field(&[STD, "ops", "Cmp"], "lt"),
        le: field(&[STD, "ops", "Cmp"], "le"),
        and: field(&[STD, "ops", "And"], "and"),
        or: field(&[STD, "ops", "Or"], "or"),
    },
    eql: EqlSyntax {
        eql: field(&[STD, "ops", "Eql", "Eql"], "eql"),
        lawful: EqlLaws {
            eq: field(&[STD, "ops", "Eql", "Lawful"], "eq"),
            refl: field(&[STD, "ops", "Eql", "Lawful"], "refl"),
        },
    },
    number: NumberSyntax {
        number: field(&[STD, "ops", "Number", "Number"], "number"),
    },
    character: CharacterSyntax {
        character: name(&[STD, "Char", "Char"]),
    },
    string: StringSyntax {
        string: name(&[STD, "Str", "Str"]),
    },
    proof: ProofSyntax {
        true_qed: name(&[SYS, "Bool", "True", "qed"]),
        true_type: name(&[SYS, "Bool", "True"]),
        false_type: name(&[SYS, "Bool", "False"]),
        holds: name(&[SYS, "Bool", "Holds"]),
    },
    equality: EqualitySyntax {
        family: name(&[STD, "Eq", "Eq"]),
        refl: name(&[STD, "Eq", "Eq", "refl"]),
        sym: name(&[STD, "Eq", "sym"]),
        trans: name(&[STD, "Eq", "trans"]),
        cong: name(&[STD, "Eq", "cong"]),
        cong2: name(&[STD, "Eq", "cong2"]),
        subst: name(&[STD, "Eq", "subst"]),
    },
    conjunction: ConjunctionSyntax {
        first: name(&[STD, "Bool", "and", "first"]),
        second: name(&[STD, "Bool", "and", "second"]),
        both: name(&[STD, "Bool", "and", "both"]),
    },
    test: TestSyntax {
        test_type: name(&[STD, "Test", "Test"]),
        main: name(&[TEST, "main"]),
    },
    program: ProgramSyntax {
        execute: field(&[STD, "Program", "Program"], "execute"),
    },
    report: ReportSyntax {
        try_type: name(&[STD, "Try", "Try"]),
        try_run: name(&[STD, "Try", "run"]),
        str_concat: name(&[STD, "Str", "concat"]),
        fmt_render: name(&[STD, "Fmt", "render"]),
        result_type: name(&[STD, "Result", "Result"]),
    },
    derivations: DerivationSyntax {
        spell: SpellDerivation {
            spell: field(&[STD, "Spell", "Spell"], "spell"),
            call: name(&[STD, "Spell", "call"]),
            record: name(&[STD, "Spell", "record"]),
            hidden: name(&[STD, "Spell", "hidden"]),
        },
        cmp: CmpDerivation {
            lt: field(&[STD, "ops", "Cmp"], "lt"),
            is_lt: name(&[STD, "Ordering", "is_lt"]),
            is_le: name(&[STD, "Ordering", "is_le"]),
        },
        ord: OrdDerivation {
            ord: field(&[STD, "ops", "Ord", "Ord"], "ord"),
            by_tag: name(&[STD, "ops", "Ord", "by_tag", "by_tag"]),
            lt: name(&[STD, "Ordering", "Ordering", "lt"]),
            eq: name(&[STD, "Ordering", "Ordering", "eq"]),
            gt: name(&[STD, "Ordering", "Ordering", "gt"]),
            laws: OrdLaws {
                flips: field(&[STD, "ops", "Ord", "Lawful"], "flips"),
                eq: field(&[STD, "ops", "Ord", "Lawful"], "eq"),
                chains: name(&[STD, "ops", "Ord", "chains"]),
                then_flips: name(&[STD, "Ordering", "then", "flips"]),
                then_first: name(&[STD, "Ordering", "then", "first"]),
                then_second: name(&[STD, "Ordering", "then", "second"]),
                chains_then: name(&[STD, "Ordering", "chains", "then"]),
                chains_le: name(&[STD, "Ordering", "chains", "le"]),
                by_tag_flips: name(&[STD, "ops", "Ord", "by_tag", "flips"]),
                by_tag_chains: name(&[STD, "ops", "Ord", "by_tag", "chains"]),
                by_tag_tied: name(&[STD, "ops", "Ord", "by_tag", "tied"]),
            },
        },
        hash: HashDerivation {
            hash: field(&[STD, "Hash", "Hash"], "hash"),
            position: name(&[STD, "Nat", "hash", "hash"]),
            delimited: name(&[STD, "Hash", "delimited", "delimited"]),
        },
        key: KeyDerivation {
            mono: field(&[STD, "Hash", "Key", "Key"], "mono"),
            then: name(&[STD, "Hash", "Key", "then"]),
            last: name(&[STD, "Hash", "Key", "last"]),
        },
    },
    entailment: EntailmentSyntax {
        or_first: name(&[STD, "Bool", "or", "of_first"]),
        or_second: name(&[STD, "Bool", "or", "of_second"]),
        prove: name(&[STD, "prove"]),
        integer: IntegerSyntax {
            abs_of_non_neg: name(&[STD, "Int", "abs", "of_non_neg"]),
            abs_of_neg: name(&[STD, "Int", "abs", "of_neg"]),
            abs_at_least: name(&[STD, "Int", "abs", "at_least"]),
            abs_at_least_negated: name(&[STD, "Int", "abs", "at_least_negated"]),
        },
        semiring: SemiringSyntax {
            add_assoc: field(&[STD, "ops", "Semiring", "Semiring"], "add_assoc"),
            add_left_comm: field(&[STD, "ops", "Semiring", "Semiring"], "add_left_comm"),
            add_zero: field(&[STD, "ops", "Semiring", "Semiring"], "add_zero"),
            add_zero_l: field(&[STD, "ops", "Semiring", "Semiring"], "add_zero_l"),
            mul_assoc: field(&[STD, "ops", "Semiring", "Semiring"], "mul_assoc"),
            mul_comm: field(&[STD, "ops", "Semiring", "Semiring"], "mul_comm"),
            mul_left_comm: field(&[STD, "ops", "Semiring", "Semiring"], "mul_left_comm"),
            mul_one: field(&[STD, "ops", "Semiring", "Semiring"], "mul_one"),
            mul_zero: field(&[STD, "ops", "Semiring", "Semiring"], "mul_zero"),
            distrib_l: field(&[STD, "ops", "Semiring", "Semiring"], "distrib_l"),
            distrib_r: field(&[STD, "ops", "Semiring", "Semiring"], "distrib_r"),
            interchange: field(&[STD, "ops", "Semiring", "Semiring"], "interchange"),
        },
        ring: RingSyntax {
            sub_eq: field(&[STD, "ops", "Ring", "Ring"], "sub_eq"),
        },
        ordered_semiring: OrderedSemiringSyntax {
            le_add: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_add",
            ),
            le_scale: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_scale",
            ),
            le_mul: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_mul",
            ),
            le_of_eq: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_of_eq",
            ),
            le_of_not: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_of_not",
            ),
            lt_of_le_ne: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "lt_of_le_ne",
            ),
            le_of_lt: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_of_lt",
            ),
            le_add_r: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_add_r",
            ),
            le_add_mono_l: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_add_mono_l",
            ),
            lt_add_mono_l: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "lt_add_mono_l",
            ),
            lt_add_mul: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "lt_add_mul",
            ),
            sub_cancel: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "sub_cancel",
            ),
            le_add_sub: field(
                &[STD, "ops", "OrderedSemiring", "OrderedSemiring"],
                "le_add_sub",
            ),
        },
        ordered_ring: OrderedRingSyntax {
            le_sub_nonneg: field(&[STD, "ops", "OrderedRing", "OrderedRing"], "le_sub_nonneg"),
        },
    },
};
