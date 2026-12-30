//! The names the compiler knows, each a declaration of `/sys` or of `/std`: the one fill of the [`SyntaxRegistry`], which the prelude's build holds to the declarations.

use crate::{
    BoundLaws, BoundedSyntax, CharacterSyntax, CmpDerivation, ConceptMethod, ConjunctionSyntax,
    DerivationSyntax, EntailmentSyntax, EqlLaws, EqlSyntax, EqualitySyntax, HashDerivation,
    IntegerSyntax, KeyDerivation, LiftSyntax, LinearSyntax, MonadSyntax, NaturalSyntax,
    NumberSyntax, OperatorSyntax, OptionSyntax, OrdDerivation, OrdLaws, ProgramSyntax, ProofSyntax,
    ReportSyntax, RootSyntax, SpellDerivation, StringSyntax, SyntaxName, SyntaxRegistry,
    TestSyntax,
};

/// Each target is stated as its module segments, so no stage has to split a path back apart to learn where the name lives.
const fn name(segments: &'static [&'static str]) -> SyntaxName {
    SyntaxName::new(segments)
}

/// One concept method: the concept's segments, and the label of the field the elaborator projects out of its witness.
const fn field(segments: &'static [&'static str], label: &'static str) -> ConceptMethod {
    ConceptMethod {
        concept: name(segments),
        field: label,
    }
}

/// The word each root is mounted at, and the one spelling of each: every name below opens with one, and [`SYNTAX`]'s `roots` carries them to every reader asking where a root is — the prelude's build that mounts them among them.
const SYS: &str = "sys";
const STD: &str = "std";

pub const SYNTAX: SyntaxRegistry = SyntaxRegistry {
    roots: RootSyntax { sys: SYS, std: STD },
    option: OptionSyntax {
        family: name(&[STD, "Option", "Option"]),
        some: name(&[STD, "Option", "Option", "some"]),
        none: name(&[STD, "Option", "Option", "none"]),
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
        not: name(&[STD, "Bool", "not"]),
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
        true_qed: name(&[STD, "Bool", "True", "qed"]),
        true_type: name(&[STD, "Bool", "True", "True"]),
        false_type: name(&[STD, "Bool", "False"]),
        holds: name(&[STD, "Bool", "Holds"]),
        known_of_holds: name(&[STD, "internal", "known_of_holds"]),
    },
    bounded: BoundedSyntax {
        nat_div: name(&[STD, "Nat", "div"]),
        nat_rem: name(&[STD, "Nat", "rem"]),
        nat_to_byte: name(&[STD, "Byte", "of_nat"]),
        int_div: name(&[STD, "Int", "div"]),
        int_rem: name(&[STD, "Int", "rem"]),
        int_to_nat: name(&[STD, "Int", "to_nat"]),
        flt_to_nat: name(&[STD, "Flt", "to_nat"]),
        flt_to_int: name(&[STD, "Flt", "to_int"]),
        flt_of_le_bytes: name(&[STD, "Flt", "of_le_bytes"]),
        bytes_get: name(&[STD, "Bytes", "get", "get"]),
        bytes_slice: name(&[STD, "Bytes", "slice", "slice"]),
        list_get: name(&[STD, "List", "get", "get"]),
        list_set: name(&[STD, "List", "set", "set"]),
        list_slice: name(&[STD, "List", "slice", "slice"]),
    },
    equality: EqualitySyntax {
        family: name(&[STD, "Eq", "Eq"]),
        refl: name(&[STD, "Eq", "Eq", "refl"]),
        sym: name(&[STD, "Eq", "sym"]),
        subst: name(&[STD, "Eq", "subst"]),
        cong: name(&[STD, "Eq", "cong"]),
    },
    conjunction: ConjunctionSyntax {
        first: name(&[STD, "Bool", "and", "first"]),
        second: name(&[STD, "Bool", "and", "second"]),
        both: name(&[STD, "Bool", "and", "both"]),
    },
    test: TestSyntax {
        test_type: name(&[STD, "Test", "Test"]),
    },
    program: ProgramSyntax {
        execute: field(&[STD, "Program", "Program"], "execute"),
    },
    report: ReportSyntax {
        str_concat: name(&[STD, "Str", "concat"]),
        fmt_render: name(&[STD, "Fmt", "render"]),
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
            ordering: name(&[STD, "Ordering", "Ordering"]),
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
        natural: NaturalSyntax {
            bound: BoundLaws {
                le_mul: name(&[STD, "Nat", "linear", "le_mul"]),
                le_of_eq: name(&[STD, "Nat", "linear", "le_of_eq"]),
                le_of_not: name(&[STD, "Nat", "linear", "le_of_not"]),
                lt_of_le_ne: name(&[STD, "Nat", "linear", "lt_of_le_ne"]),
                lt_of_ge_ne: name(&[STD, "Nat", "linear", "lt_of_ge_ne"]),
            },
            le_of_lt: name(&[STD, "Nat", "linear", "le_of_lt"]),
            le_add_l: name(&[STD, "Nat", "linear", "le_add_l"]),
            add_back: name(&[STD, "Nat", "sub", "add_back"]),
            le_add_sub: name(&[STD, "Nat", "linear", "le_add_sub"]),
            sub_le: name(&[STD, "Nat", "linear", "sub_le"]),
            div_mod: name(&[STD, "Nat", "DivMod", "of"]),
        },
        integer: IntegerSyntax {
            bound: BoundLaws {
                le_mul: name(&[STD, "Int", "linear", "le_mul"]),
                le_of_eq: name(&[STD, "Int", "linear", "le_of_eq"]),
                le_of_not: name(&[STD, "Int", "linear", "le_of_not"]),
                lt_of_le_ne: name(&[STD, "Int", "linear", "lt_of_le_ne"]),
                lt_of_ge_ne: name(&[STD, "Int", "linear", "lt_of_ge_ne"]),
            },
            abs_of_non_neg: name(&[STD, "Int", "abs", "of_non_neg"]),
            abs_of_neg: name(&[STD, "Int", "abs", "of_neg"]),
            abs_at_least: name(&[STD, "Int", "linear", "abs_at_least"]),
            abs_at_least_negated: name(&[STD, "Int", "linear", "abs_at_least_negated"]),
            div_mod: name(&[STD, "Int", "DivMod", "of"]),
        },
        linear: LinearSyntax {
            whole: name(&[STD, "Int", "linear", "whole"]),
            atom: name(&[STD, "Int", "linear", "Poly", "atom"]),
            literal: name(&[STD, "Int", "linear", "Poly", "literal"]),
            add: name(&[STD, "Int", "linear", "Poly", "add"]),
            sub: name(&[STD, "Int", "linear", "Poly", "sub"]),
            mul: name(&[STD, "Int", "linear", "Poly", "mul"]),
            leaf: name(&[STD, "Int", "linear", "Env", "leaf"]),
            branch: name(&[STD, "Int", "linear", "Env", "branch"]),
        },
    },
};
