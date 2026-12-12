//! The fixtures another crate's suites lower a source through: the registry of compiler-known names the lowering's suites declare as source, whose spellings are load-bearing where a suite writes the declarations they name — the lowering's `unused_declaration` among them — and the refusal a lowering's unresolved names make ([`unresolved`]).

use {
    curios_common::{
        CharacterSyntax, CmpDerivation, ConceptField, ConjunctionSyntax, DerivationSyntax,
        EntailmentSyntax, EqlLaws, EqlSyntax, EqualitySyntax, HashDerivation, IntegerSyntax,
        KeyDerivation, LiftSyntax, MonadSyntax, NaturalSyntax, NumberSyntax, OperatorSyntax,
        OptionSyntax, OrdDerivation, OrdLaws, OrderSyntax, ProgramSyntax, ProofSyntax,
        ReportSyntax, RingSyntax, RootSyntax, SpellDerivation, StringSyntax, SyntaxName,
        SyntaxRegistry, TestSyntax,
    },
    curios_surface::Minted,
    std::collections::HashSet,
};

pub const fn registry_name(segments: &'static [&'static str]) -> SyntaxName {
    SyntaxName::new(segments)
}

pub const fn registry_field(
    segments: &'static [&'static str],
    label: &'static str,
) -> ConceptField {
    ConceptField {
        concept: registry_name(segments),
        field: label,
    }
}

pub const SYNTAX: SyntaxRegistry = SyntaxRegistry {
    roots: RootSyntax {
        sys: "sys",
        std: "std",
        test: "test",
    },
    option: OptionSyntax {
        family: registry_name(&["sys", "Option"]),
        some: registry_name(&["sys", "Option", "some"]),
        none: registry_name(&["sys", "Option", "none"]),
    },
    monad: MonadSyntax {
        bind: registry_field(&["std", "ops", "Monad"], "bind"),
    },
    lift: LiftSyntax {
        lift: registry_field(&["std", "Lift"], "lift"),
    },
    operator: OperatorSyntax {
        add: registry_field(&["std", "Add"], "add"),
        sub: registry_field(&["std", "Subtract"], "sub"),
        mul: registry_field(&["std", "Multiply"], "mul"),
        div: registry_field(&["std", "Divide"], "div"),
        rem: registry_field(&["std", "Remainder"], "rem"),
        lt: registry_field(&["std", "Compare"], "lt"),
        le: registry_field(&["std", "Compare"], "le"),
        and: registry_field(&["std", "And"], "and"),
        or: registry_field(&["std", "Or"], "or"),
    },
    eql: EqlSyntax {
        eql: registry_field(&["std", "Equal", "Equal"], "eql"),
        lawful: EqlLaws {
            eq: registry_field(&["std", "Equal", "Lawful"], "eq"),
            refl: registry_field(&["std", "Equal", "Lawful"], "refl"),
        },
    },
    number: NumberSyntax {
        number: registry_field(&["std", "Number"], "number"),
    },
    character: CharacterSyntax {
        character: registry_name(&["std", "Char", "Char"]),
    },
    string: StringSyntax {
        string: registry_name(&["std", "Str", "Str"]),
    },
    proof: ProofSyntax {
        true_qed: registry_name(&["std", "Bool", "True", "qed"]),
        true_type: registry_name(&["std", "Bool", "True"]),
        false_type: registry_name(&["std", "Bool", "False"]),
        holds: registry_name(&["std", "Bool", "Holds"]),
    },
    equality: EqualitySyntax {
        family: registry_name(&["std", "Eq", "Eq"]),
        refl: registry_name(&["std", "Eq", "Eq", "refl"]),
        sym: registry_name(&["std", "Eq", "sym"]),
        trans: registry_name(&["std", "Eq", "trans"]),
        cong: registry_name(&["std", "Eq", "cong"]),
        cong2: registry_name(&["std", "Eq", "cong2"]),
        subst: registry_name(&["std", "Eq", "subst"]),
    },
    conjunction: ConjunctionSyntax {
        first: registry_name(&["std", "Bool", "and", "first"]),
        second: registry_name(&["std", "Bool", "and", "second"]),
        both: registry_name(&["std", "Bool", "and", "both"]),
    },
    test: TestSyntax {
        test_type: registry_name(&["std", "Test", "Test"]),
        main: registry_name(&["test", "main"]),
    },
    program: ProgramSyntax {
        execute: registry_field(&["std", "Program"], "execute"),
    },
    report: ReportSyntax {
        try_type: registry_name(&["std", "Try"]),
        try_run: registry_name(&["std", "Try", "run"]),
        str_concat: registry_name(&["std", "Str", "concat"]),
        fmt_render: registry_name(&["std", "Fmt", "render"]),
        result_type: registry_name(&["std", "Result"]),
    },
    // These spellings are load-bearing for the lowering's `unused_declaration` suite, which declares them as source and asserts the references that follow: a row whose concept does not match what the source declares yields no vocabulary at all, and that suite is what says so.
    derivations: DerivationSyntax {
        spell: SpellDerivation {
            spell: registry_field(&["std", "Spell", "Spell"], "spell"),
            call: registry_name(&["std", "Spell", "call"]),
            record: registry_name(&["std", "Spell", "record"]),
            hidden: registry_name(&["std", "Spell", "hidden"]),
        },
        cmp: CmpDerivation {
            lt: registry_field(&["std", "ops", "Cmp"], "lt"),
            is_lt: registry_name(&["std", "Ordering", "is_lt"]),
            is_le: registry_name(&["std", "Ordering", "is_le"]),
        },
        ord: OrdDerivation {
            ord: registry_field(&["std", "ops", "Ord", "Ord"], "ord"),
            by_tag: registry_name(&["std", "ops", "Ord", "by_tag", "by_tag"]),
            lt: registry_name(&["std", "Ordering", "Ordering", "lt"]),
            eq: registry_name(&["std", "Ordering", "Ordering", "eq"]),
            gt: registry_name(&["std", "Ordering", "Ordering", "gt"]),
            laws: OrdLaws {
                flips: registry_field(&["std", "ops", "Ord", "Lawful"], "flips"),
                eq: registry_field(&["std", "ops", "Ord", "Lawful"], "eq"),
                chains: registry_name(&["std", "ops", "Ord", "chains"]),
                then_flips: registry_name(&["std", "Ordering", "then", "flips"]),
                then_first: registry_name(&["std", "Ordering", "then", "first"]),
                then_second: registry_name(&["std", "Ordering", "then", "second"]),
                chains_then: registry_name(&["std", "Ordering", "chains", "then"]),
                chains_le: registry_name(&["std", "Ordering", "chains", "le"]),
                by_tag_flips: registry_name(&["std", "ops", "Ord", "by_tag", "flips"]),
                by_tag_chains: registry_name(&["std", "ops", "Ord", "by_tag", "chains"]),
                by_tag_tied: registry_name(&["std", "ops", "Ord", "by_tag", "tied"]),
            },
        },
        hash: HashDerivation {
            hash: registry_field(&["std", "Digest", "Digest"], "digest"),
            position: registry_name(&["std", "Nat", "hash", "hash"]),
            delimited: registry_name(&["std", "Digest", "delimited", "delimited"]),
        },
        key: KeyDerivation {
            mono: registry_field(&["std", "Digest", "Key", "Key"], "mono"),
            then: registry_name(&["std", "Digest", "Key", "then"]),
            last: registry_name(&["std", "Digest", "Key", "last"]),
        },
    },
    entailment: EntailmentSyntax {
        or_first: registry_name(&["std", "Bool", "or", "of_first"]),
        or_second: registry_name(&["std", "Bool", "or", "of_second"]),
        prove: registry_name(&["std", "prove"]),
        nat: OrderSyntax {
            add: registry_name(&["std", "Nat", "le", "add"]),
            scale: registry_name(&["std", "Nat", "le", "mul_mono_r"]),
            mul: registry_name(&["std", "Nat", "le", "mul"]),
            of_eq: registry_name(&["std", "Nat", "le", "of_eq"]),
            of_not: registry_name(&["std", "Nat", "le", "of_not"]),
            of_le_ne: registry_name(&["std", "Nat", "lt", "of_le_ne"]),
        },
        int: OrderSyntax {
            add: registry_name(&["std", "Int", "le", "add"]),
            scale: registry_name(&["std", "Int", "le", "mul_mono_r"]),
            mul: registry_name(&["std", "Int", "le", "mul"]),
            of_eq: registry_name(&["std", "Int", "le", "of_eq"]),
            of_not: registry_name(&["std", "Int", "le", "of_not"]),
            of_le_ne: registry_name(&["std", "Int", "lt", "of_le_ne"]),
        },
        natural: NaturalSyntax {
            below: registry_name(&["std", "Nat", "le", "add_r"]),
            above: registry_name(&["std", "Nat", "lt", "add_mul_lt"]),
            shift: registry_name(&["std", "Nat", "le", "add_mono_l"]),
            difference: registry_name(&["std", "Nat", "le", "add_sub_cancel"]),
            residual: registry_name(&["std", "Nat", "le", "add_sub"]),
            of_lt: registry_name(&["std", "Nat", "le", "of_lt"]),
        },
        integer: IntegerSyntax {
            abs_of_non_neg: registry_name(&["std", "Int", "abs", "of_non_neg"]),
            abs_of_neg: registry_name(&["std", "Int", "abs", "of_neg"]),
            abs_at_least: registry_name(&["std", "Int", "abs", "at_least"]),
            abs_at_least_negated: registry_name(&["std", "Int", "abs", "at_least_negated"]),
            below: registry_name(&["std", "Int", "le", "add_r"]),
            above: registry_name(&["std", "Int", "lt", "add_mono_l"]),
            shift: registry_name(&["std", "Int", "le", "add_mono_l"]),
        },
        ring: RingSyntax {
            add_assoc: registry_name(&["std", "Int", "add", "assoc"]),
            add_left_comm: registry_name(&["std", "Int", "add", "left_comm"]),
            add_zero: registry_name(&["std", "Int", "add", "zero"]),
            add_zero_l: registry_name(&["std", "Int", "add", "zero_l"]),
            mul_assoc: registry_name(&["std", "Int", "mul", "assoc"]),
            mul_comm: registry_name(&["std", "Int", "mul", "comm"]),
            mul_left_comm: registry_name(&["std", "Int", "mul", "left_comm"]),
            mul_one: registry_name(&["std", "Int", "mul", "one"]),
            mul_zero: registry_name(&["std", "Int", "mul", "zero"]),
            distrib_l: registry_name(&["std", "Int", "mul", "distrib_l"]),
            distrib_r: registry_name(&["std", "Int", "mul", "distrib_r"]),
            interchange: registry_name(&["std", "Int", "mul", "interchange"]),
            minus_one: registry_name(&["std", "Int", "mul", "minus_one"]),
            sub_nonneg: registry_name(&["std", "Int", "le", "sub_nonneg"]),
            nonneg_nonneg: registry_name(&["std", "Int", "le", "nonneg_nonneg"]),
        },
    },
};

/// The names a lowering filed as resolving to nothing, as the refusal they are: each rendered as elaboration reports it, a line apart, declaration by declaration in the order of their names, the entry's last. `Ok` where it filed none.
pub fn unresolved(minted: &Minted) -> Result<(), String> {
    let mut seen = HashSet::new();
    let filed = minted
        .each()
        .map(|(_, mints)| mints)
        .filter(|mints| seen.insert(std::ptr::from_ref(*mints)))
        .chain([&minted.entry])
        .flat_map(|mints| mints.unbound.values())
        .map(ToString::to_string)
        .collect::<Vec<_>>();

    match filed.is_empty() {
        true => Ok(()),
        false => Err(filed.join("\n")),
    }
}
