//! The mark a telescope's member is written under, and what a site does with a form its rule refuses.
//!
//! A member is plain, implicit (`@`) or a witness (`use`), and after the mark comes what the site's plain member would be: a type where the site declares, a binder where it binds, a value where it supplies. A `use` member has no binder anywhere. [`parse_mark`] is the one place a mark is read, so a site that does not take one says so by its own rule rather than leaving the next alternative to report the token it did not expect.
//!
//! **A refused form is read, held, and raised once the site is known.** `(@A, use Show(A), x)` opens a function type and a lambda alike, and only the arrow after it says which, so neither grammar may refuse a member where it stands: whichever is tried first would commit a refusal of a program that is valid as the other. A member parser therefore answers with a [`Read`] — the member, or the report [`refused`] builds over the text the form covers — and the site hands its list to [`members`] past the token that discriminates it. A site nothing else can be read as — a declaration's parameters, a payload, a field, a constructor pattern — raises where the mark stands.

use {
    super::{
        Grammar, parse_bound_word, parse_identifier, parse_keyword, parse_label, parse_literal,
        parse_member_word, slot_of,
    },
    crate::{Slot, Term, parse_term},
    curios_common::{Keyword, Plicity},
    curios_parse::{
        Mark, Parsed, Parser, ParserError, ParserState, commit, look_ahead, pure, raise, refusal,
    },
};

/// What refuses a binder after `use` where the site declares.
pub const USE_HAS_NO_BINDER: &[&str] = &[
    "a `use` member has no binder",
    "a witness is reached by resolution, never by name",
    "write the premise alone, `use Show(A)`",
];

/// What refuses a binder after `use` where the site binds.
pub const USE_BINDS_NOTHING: &[&str] = &[
    "a `use` member has no binder",
    "a witness is reached by resolution, never by name",
    "write the member as `use _`",
];

/// What refuses `use _` where the site declares.
pub const USE_PLACE_STATES_NO_TYPE: &[&str] = &[
    "`use _` holds a place and states no type",
    "a signature writes the premise, `use Show(A)`",
];

/// What refuses a plain or `@` member written as its type alone in a definition's telescope.
pub const DEFINITION_NAMES_ITS_MEMBERS: &[&str] = &[
    "a definition names its plain and `@` parameters",
    "write `x: T` or `@x: T`",
    "write `_` in the name's place where the body never names it",
];

/// What refuses an `@` member written as its type alone where the site declares a binder: a function type's parameter and a constructor's payload.
pub const IMPLICIT_MEMBER_IS_NAMED: &[&str] = &[
    "an `@` member is written with its name",
    "write `@x: T`",
    "write `_` in the name's place where nothing names it",
];

/// What refuses a structure's `@` field written as its type alone: a field has a name of its own, which `_` is not ([`FIELD_HAS_A_NAME`]).
pub const HIDDEN_FIELD_IS_NAMED: &[&str] = &[
    "a structure's `@` field is written with its name",
    "write `@x: T`",
];

/// What refuses `_` where a field is labelled, in a structure or a tuple type.
pub const FIELD_HAS_A_NAME: &[&str] = &[
    "`_` is no field's name",
    "name the field, `x: T`, or write a plain field as its type alone",
];

/// What refuses `_` where a literal or a pattern labels a field.
pub const LABEL_HAS_A_NAME: &[&str] = &[
    "`_` is no field's name",
    "name the field, `x = …`, or leave its label out",
];

/// What refuses `_` before a constructor pattern's payloads.
pub const TAG_HAS_A_NAME: &[&str] = &[
    "`_` is no constructor's name",
    "write `_` alone where any value will do",
];

/// What refuses `_` where a witness gives a method.
pub const METHOD_HAS_A_NAME: &[&str] = &["`_` is no method's name"];

/// What refuses `_` where a declaration is named.
pub const DECLARATION_HAS_A_NAME: &[&str] = &["`_` is no declaration's name"];

/// What refuses `_` where a definition is named, which may have been written for what it checks alone.
pub const DEFINITION_HAS_A_NAME: &[&str] = &[
    "`_` is no definition's name",
    "a claim to check takes a name, or is a `test`",
];

/// What refuses a type after `use` where the site binds.
pub const BINDER_STATES_NO_USE_TYPE: &[&str] = &[
    "a `use` member is written `use _` here",
    "its type is the expected function type's to state",
    "to state it, write a `def`, or a `let` with its parameters",
];

/// What refuses a term where a lambda's or a field sugar's parameter binds.
pub const PARAMETER_IS_A_PATTERN: &[&str] = &[
    "a parameter is a name or a pattern",
    "write a name, `_`, or a pattern such as `(a, b)`",
];

/// What refuses a binder written with no type where the dialect states each one: Curios/Core's, which leaves no domain to an elaborator.
pub const BINDER_STATES_ITS_TYPE: &[&str] =
    &["a binder states its type in Curios/Core", "write `x: T`"];

/// What refuses a type after `@` where the site binds.
pub const BINDER_FOLLOWS_IMPLICIT: &[&str] = &[
    "after `@` a binder is read here, not a type",
    "write `@_`, or `@_: T` to state the type",
];

/// What refuses a `use` member among a constructor's payload.
pub const PAYLOAD_TAKES_NO_USE: &[&str] = &[
    "a constructor's payload takes no `use` member",
    "a payload is plain or `@`",
];

/// What refuses a mark on an index.
pub const INDEX_TAKES_NO_MARK: &[&str] = &[
    "an index takes no mark",
    "a family's indices are always written",
];

/// What refuses a `use` member among a structure's fields.
pub const STRUCT_FIELD_TAKES_NO_USE: &[&str] = &[
    "a structure's field takes no `use` member",
    "its premise is a `use` parameter, `struct S(K: Type, use C(K))`",
    "a field is plain or `@`",
];

/// What refuses an `@` member among a concept's fields.
pub const CONCEPT_FIELD_TAKES_NO_IMPLICIT: &[&str] = &[
    "a concept's field takes no `@`",
    "it is a method, or a superclass written `use Concept(args)`",
];

/// What refuses a mark on a field of a tuple type.
pub const TUPLE_FIELD_TAKES_NO_MARK: &[&str] = &[
    "a tuple type's field takes no mark",
    "a hidden field belongs to a structure",
    "write `struct S: Type { n: Nat, @positive: Holds(0 < n) }`",
];

/// What refuses a `use` member in a constructor pattern.
pub const PATTERN_TAKES_NO_USE: &[&str] = &[
    "a pattern takes no `use` member",
    "a constructor's payload is plain or `@`",
];

/// A member a site read, or the report of the form it read in that member's place.
pub type Read<T> = Result<T, ParserError>;

/// The mark a member or an argument is written under: `use`, `@`, or nothing.
pub fn parse_mark<'a>(state: ParserState<'a>) -> Parsed<'a, Plicity> {
    parse_keyword(Keyword::Use)
        .map(|()| Plicity::Witness)
        .or(parse_literal("@").map(|()| Plicity::Implicit))
        .or(pure(Plicity::Explicit))
        .parse(state)
}

/// The report that the text from `start` to here breaks `rule`, as the read a site holds in a member's place.
pub fn refused<'a, T: 'a>(
    start: &Mark,
    rule: &'static [&'static str],
) -> impl Parser<'a, Read<T>> + use<'a, T> {
    refusal(start, rule).map(Err)
}

/// The members a site read, or the first report among them raised as the site's own. Called past the token that makes the text this site's, which is what lets the report commit.
pub fn members<'a, T: 'a>(read: Vec<Read<T>>) -> impl Parser<'a, Vec<T>> {
    move |state: ParserState<'a>| {
        (match read.into_iter().collect::<Result<Vec<_>, _>>() {
            Ok(members) => pure(members).boxed(),
            Err(report) => commit(raise(report)).boxed(),
        })
        .parse(state)
    }
}

/// One read raised where it stands, for a site no other grammar reads.
pub fn raised<'a, T: 'a>(read: impl Parser<'a, Read<T>>) -> impl Parser<'a, T> {
    move |state: ParserState<'a>| {
        read.flat_map(|read| match read {
            Ok(member) => pure(member).boxed(),
            Err(report) => commit(raise(report)).boxed(),
        })
        .parse(state)
    }
}

/// Whether a member ends here: at the separator, or at the bracket that closes its list.
pub fn member_ends<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(
        parse_literal(",")
            .or(parse_literal(")"))
            .or(parse_literal("}")),
    )
    .parse(state)
}

/// The word `_`, alone.
fn parse_wildcard<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    parse_identifier
        .and_then(|word| match word {
            "_" => Ok(()),
            _ => Err("expected: `_`"),
        })
        .parse(state)
}

/// What follows `use` where the site declares: the premise's type. A binder before it, or a bare `_` in its place, is read whole and reported; `start` is where the mark was written.
pub fn parse_premise<'a, D: Grammar>(start: Mark) -> impl Parser<'a, Read<Term<D>>> {
    let (bound, placed) = (start.clone(), start);

    move |state: ParserState<'a>| {
        parse_member_word
            .and_drop(parse_term::<D>)
            .flat_map(move |_| refused(&bound, USE_HAS_NO_BINDER))
            .or(parse_wildcard
                .and_drop(member_ends)
                .flat_map(move |()| refused(&placed, USE_PLACE_STATES_NO_TYPE)))
            .or(parse_term::<D>.map(Ok))
            .parse(state)
    }
}

/// What follows `use` where the site declares and its binder may be read by a later member: in Curios/Core the word it binds, under what its decorator states of the binder, and its type, `use d: Show(A)`, or its type alone; in a program its type alone, as [`parse_premise`] reads it.
pub fn parse_named_premise<'a, D: Grammar>(
    start: Mark,
) -> impl Parser<'a, Read<(Option<Slot<D>>, Term<D>)>> {
    move |state: ParserState<'a>| {
        let premise = parse_premise::<D>(start.clone()).map(|read| read.map(|type_| (None, type_)));
        match D::NAMES_WITNESSES {
            true => parse_named_member
                .map(|(slot, type_)| Ok((Some(slot), type_)))
                .or(premise)
                .parse(state),
            false => premise.parse(state),
        }
    }
}

/// A plain or `@` member where the site declares and a name is optional: `word: type`, as [`parse_named_member`] reads it, or the type alone. A hidden member is written under its name, so one written as its type alone is read and its report held, the list being a lambda's as readily until its arrow. A decorator no word follows is a decorated type's, read as one.
pub fn parse_declared_member<'a, D: Grammar>(
    start: Mark,
    plicity: Plicity,
) -> impl Parser<'a, Read<(Option<Slot<D>>, Term<D>)>> {
    move |state: ParserState<'a>| {
        parse_named_member
            .map(|(slot, type_)| Ok((Some(slot), type_)))
            .or(parse_term::<D>.flat_map(move |type_| match plicity {
                Plicity::Implicit => refused(&start, IMPLICIT_MEMBER_IS_NAMED).boxed(),
                Plicity::Explicit | Plicity::Witness => pure(Ok((None, type_))).boxed(),
            }))
            .parse(state)
    }
}

/// A member written with a word before its colon, `word: type`: the name its binder takes, or `_` where nothing reads one, under what Curios/Core's decorator states of the binder.
pub fn parse_named_member<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, (Slot<D>, Term<D>)> {
    D::parse_fields
        .and(parse_bound_word)
        .and(parse_term::<D>)
        .map(|((core, word), type_)| (slot_of(core, word), type_))
        .parse(state)
}

/// What follows `use` where the site binds: `_`, the member's place. A name or a type there is read whole and reported; `start` is where the mark was written.
pub fn parse_place<'a, D: Grammar>(start: Mark) -> impl Parser<'a, Read<()>> {
    let (named, typed) = (start.clone(), start);

    move |state: ParserState<'a>| {
        parse_wildcard
            .and_drop(member_ends)
            .map(Ok)
            .or(parse_label
                .and_drop(member_ends)
                .flat_map(move |_| refused(&named, USE_BINDS_NOTHING)))
            // A type, or `_` and then a type, which no term is.
            .or(parse_term::<D>
                .map(|_| ())
                .or(parse_wildcard.map(|_| ()))
                .and_drop(
                    parse_literal(":")
                        .and_keep(parse_term::<D>)
                        .map(|_| ())
                        .or(pure(())),
                )
                .flat_map(move |()| refused(&typed, BINDER_STATES_NO_USE_TYPE)))
            .parse(state)
    }
}
