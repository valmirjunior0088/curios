use {
    super::{
        CONCEPT_FIELD_TAKES_NO_IMPLICIT, Grammar, HIDDEN_FIELD_IS_NAMED, INDEX_TAKES_NO_MARK,
        PAYLOAD_TAKES_NO_USE, STRUCT_FIELD_TAKES_NO_USE, members, name_from_segments,
        parse_apply_argument, parse_declared_member, parse_field_equals, parse_field_member,
        parse_func_pattern_param, parse_func_sugar_param, parse_func_type_param, parse_identifier,
        parse_keyword, parse_keyword_at, parse_let_signature, parse_literal, parse_mark,
        parse_name, parse_named_member, parse_named_premise, parse_prop, parse_segments,
        parse_terminator, parse_type, parse_written_word, raised, sugar,
    },
    crate::{
        Binder, CasePayloadParam, ConceptField, DOC_BEFORE_NOTHING, Dialect, Doc, FuncTypeParam,
        GroupItem, InductIndex, Label, Module, Name, Program, Slot, StructField, Term, TopCase,
        TopConcept, TopForeign, TopInduct, TopItem, TopLet, TopMod, TopStruct, TopTest, TopUse,
        TopWitness, UseGroup, WitnessField, WordAt, into_module, left_open, one_of, parse_body,
        parse_declared_label, parse_doc, parse_identifier_raw, parse_term, parse_whitespace,
        parse_whitespace_past_broken, places_in_module, reserved_keyword, text_after, word_after,
    },
    curios_abi::{NEVER, WireLeaf, WireResults, WireReturn, WireSignature, WireType},
    curios_common::{Keyword, Plicity, Span, is_reserved, recurse},
    curios_parse::{
        Boxed, Mark, Parsed, Parser, ParserError, ParserState, Recovered, Stated, commit, ended,
        fail, fail_at, fail_from, look_ahead, many0, mark, not_ahead, pure, raise, recover_until,
        refusal, sep_by0_trailing, sep_by1_trailing, spanned, tagging, take_eof, take_exact,
    },
    std::iter,
};

pub fn parse_pub<'a>(state: ParserState<'a>) -> Parsed<'a, bool> {
    parse_keyword(Keyword::Pub)
        .map(|()| true)
        .or(pure(false))
        .parse(state)
}

/// What refuses a documentation comment above an import: nothing documents a `use`, since an import has no page and a re-export links to the declaration it re-exports.
const DOC_BEFORE_USE: &[&str] = &[
    "a documentation comment cannot precede `use`",
    "an import is not a declaration",
    "a re-export is read at the declaration it re-exports",
];

/// What refuses a documentation comment above a test, which is never part of an interface.
const DOC_BEFORE_TEST: &[&str] = &[
    "a documentation comment cannot precede `test`",
    "a test is not part of the interface",
];

/// The head of a later member of an `and` group, as [`parse_and_head`] reads it: its documentation comment, what Curios/Core's decorator states, its `pub`, and where the `and` was read.
pub struct AndHead<F> {
    pub doc: Option<Doc>,
    pub fields: F,
    pub vis_pub: bool,
    pub word: Span,
}

/// The head of a later member of an `and` group: its documentation comment, its `pub`, and the `and` itself.
///
/// Recoverable when there is no documentation, since the absence of `and` is how a group ends. With one, the keyword after the block — past a `pub` — decides: `and` makes it this group's next member, so a failure past it is the diagnosis; another word makes it the next item's, so the group ends recoverably and the item loop reads the block again; anything else is nothing the block may document.
pub fn parse_and_head<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, AndHead<D::Fields>> {
    parse_doc
        .flat_map(|doc| {
            let head = D::parse_fields
                .and(parse_pub)
                .and(parse_keyword_at(Keyword::And));
            let Some(doc) = doc else {
                return head
                    .map(|((fields, vis_pub), word)| AndHead {
                        doc: None,
                        fields,
                        vis_pub,
                        word,
                    })
                    .boxed();
            };

            let word = word_after(&doc);
            match Keyword::read(word) {
                Some(Keyword::And) => head
                    .map_err(DOC_BEFORE_NOTHING)
                    .map(move |((fields, vis_pub), word)| AndHead {
                        doc: Some(doc.clone()),
                        fields,
                        vis_pub,
                        word,
                    })
                    .boxed(),
                Some(Keyword::End) => commit(fail(DOC_BEFORE_NOTHING)).boxed(),
                None if word.is_empty() => commit(fail(DOC_BEFORE_NOTHING)).boxed(),
                // Recoverable: another word hands the block to the next item, which reads it again.
                _ => fail(DOC_BEFORE_NOTHING).boxed(),
            }
        })
        .parse(state)
}

/// `parser`, refused with the documentation diagnosis when `doc` is present and the parser fails — for a member's head token, whose absence after a documentation comment is exactly that mistake.
fn documented<'a, T: 'a>(doc: &Option<Doc>, parser: impl Parser<'a, T> + 'a) -> Boxed<'a, T> {
    match doc {
        Some(_) => commit(parser.map_err(DOC_BEFORE_NOTHING)).boxed(),
        None => parser.boxed(),
    }
}

// A `test` declaration: `test name => body;`. `pub` is refused by name: a test's identifier is its report line, not an export.
//
// Like `satisfy`, `test` stays a contextual word everywhere else, and the label is exactly how far that reaches. The label's own refusal stays recoverable because the head is already eaten when this runs: its failure sits past the item loop's choice point, so uncaught it would abort the loop rather than end it, and `test(1)` could not be a program's tail. Past the label there is nothing to fall through to — `test name` is two names in a row and so no term at all — so the rest commits and reports its own fault.
pub fn parse_top_test<'a>(vis_pub: bool, word: Span) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        (match vis_pub {
            true => fail(&[
                "a test is never `pub`",
                "its name is its report line, not an export",
            ])
            .boxed(),
            false => pure(()).boxed(),
        }
        .and_keep(parse_test_member(()))
        .map(|test| {
            TopItem::Test(TopTest {
                word: WordAt::at(word.clone()),
                ..test
            })
        }))
        .parse(state)
    }
}

/// A test past its word: its name, its value and the `;` after it, the value committed past the label.
pub fn parse_test_member<'a, D: Grammar>(fields: D::Fields) -> impl Parser<'a, TopTest<D>> {
    move |state: ParserState<'a>| {
        D::declaring(
            fields.clone(),
            commit(
                parse_literal("=>")
                    .and_keep(parse_body::<D>)
                    .and_drop(parse_terminator("a `test`"))
                    .and_drop(parse_whitespace),
            ),
        )
        .map(|((core, label), body)| TopTest {
            word: WordAt::default(),
            core,
            label,
            body,
        })
        .parse(state)
    }
}

/// One member of a `let` group past its word, or past the `and` of a later one: its name and its signature.
pub fn parse_let_member<'a, D: Grammar>(
    doc: Option<Doc>,
    fields: D::Fields,
    vis_pub: bool,
) -> impl Parser<'a, TopLet<D>> {
    D::declaring(fields, parse_let_signature::<D>).map(move |((core, label), signature)| TopLet {
        word: WordAt::default(),
        doc: doc.clone(),
        core,
        vis_pub,
        label,
        signature,
    })
}

// A top-level `let` item: one definition, or the group `let f … and g …;`. Each member takes its own `pub` — before `let` for the first, before `and` for each later one — and one `;` terminates the whole item.
pub fn parse_top_let<'a>(doc: Option<Doc>, vis_pub: bool) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        parse_let_member::<Program>(doc.clone(), (), vis_pub)
            .flat_map(move |first| {
                // The item declares what its head declared: a failure anywhere after the first member — a later member, the `;` — is named for the first, whatever a later member's own tag said.
                let tag = first.label.to_string();
                tagging(
                    Some(tag),
                    many0(move || {
                        parse_and_head::<Program>.flat_map(move |head| {
                            commit(parse_let_member::<Program>(head.doc, (), head.vis_pub)).map(
                                move |member| TopLet {
                                    word: WordAt::at(head.word.clone()),
                                    ..member
                                },
                            )
                        })
                    })
                    // Committed for the body's reason: a first member read to the end of its body is a declaration and nothing else, the local reading being the same text failing the same way, so the `;` it owes is the item's own to report and the loop recovers past it.
                    .and_drop(commit(
                        parse_terminator("a `let`").and_drop(parse_whitespace),
                    )),
                )
                .map(move |rest| (first, rest))
            })
            .map(|(first, rest)| iter::once(first).chain(rest).collect())
            .map(TopItem::Let)
            .parse(state)
    }
}

/// The words a wire type is one of, which the refusal of anything else names, read from where the wire states them: one that takes an element with its parentheses.
fn wire_type_expected() -> Vec<String> {
    let words = WireType::words().map(|word| match WireType::elemented(word) {
        Some(_) => format!("{word}(...)"),
        None => word.to_string(),
    });
    vec!["expected: a wire type".to_string(), one_of(words)]
}

/// The words a `List`'s or an `Option`'s element is one of.
fn wire_leaf_expected() -> Vec<String> {
    let elemented = WireType::words()
        .filter(|word| WireType::elemented(word).is_some())
        .map(|word| format!("`{word}`"))
        .collect::<Vec<_>>();
    let leaves = WireLeaf::ALL.map(|leaf| WireType::from(leaf).word().to_string());
    vec![
        format!("expected: a {} element type", elemented.join(" or ")),
        one_of(leaves),
        "neither nests".to_string(),
    ]
}

/// The facts of what was `expected`, with the word obtained in its place said before them, as what is found is said before what was owed.
fn obtained_instead(mut expected: Vec<String>, obtained: &str) -> Vec<String> {
    expected.insert(0, format!("obtained: `{obtained}`"));
    expected
}

/// What refuses a word that takes an element written with none.
fn states_its_element(word: &str) -> String {
    let example = WireType::Nat.word();
    format!("`{word}` is written with its element type, as in `{word}({example})`")
}

/// What refuses a result that no form of one begins.
fn wire_result_expected() -> Vec<String> {
    vec![
        "expected: a wire result".to_string(),
        format!("a wire type, a braced list of labelled wire types, `{{}}` for none, or `{NEVER}`"),
    ]
}

// A `List` or `Option` element type — the wire grammar minus `List` and `Option` themselves. Splitting it out of `parse_wire_type` is what makes `List(List(T))` and `Option(List(T))` unwritable: codegen forces and embeds exactly one level at the host boundary, so a second one would silently hand the host rope structs instead of flat arrays.
fn parse_wire_leaf<'a>(state: ParserState<'a>) -> Parsed<'a, WireLeaf> {
    refuse_qualified_wire_name
        .and_keep(mark().and(parse_identifier.map_err(wire_leaf_expected())))
        .flat_map(|(start, name)| match WireLeaf::read(name) {
            Some(leaf) => pure(leaf).boxed(),
            // A word read here is an element type or nothing, so the refusal commits and is the diagnosis. Left to backtrack it reached no reader at all: the enclosing list took the failure for an empty one and the `)` after it complained instead, naming a paren for a mistake about a type.
            None => commit(fail_from(
                &start,
                obtained_instead(wire_leaf_expected(), name),
            ))
            .boxed(),
        })
        .parse(state)
}

// A wire type is one of a closed set of bare words, so a path spelled with `/` is refused by name rather than left to `parse_identifier`, which stops at the slash and lets the enclosing paren take the blame.
fn refuse_qualified_wire_name<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    commit(not_ahead("/").map_err(&[
        "a wire type is written bare, `Nat` rather than `/std/Nat`",
        "the wire grammar is its own closed vocabulary and resolves no names",
    ]))
    .parse(state)
}

// One of the wire types, by its own closed grammar — not an ordinary Curios type, so this needs no name resolution: the words `curios-abi` states are the only ones read here, `List(T)` and `Option(T)` taking a leaf.
pub fn parse_wire_type<'a>(state: ParserState<'a>) -> Parsed<'a, WireType> {
    refuse_qualified_wire_name
        .and_keep(mark().and(parse_identifier.map_err(wire_type_expected())))
        .flat_map(
            |(start, name)| match (WireType::read(name), WireType::elemented(name)) {
                (Some(type_), _) => pure(type_).boxed(),
                // A word that takes an element is read, so its element follows or nothing does. Left to backtrack, an operand list came back empty and its `)` complained where the word stands.
                (None, Some(wrap)) => commit(
                    parse_literal("(")
                        .map_err(states_its_element(name))
                        .and_keep(parse_wire_leaf)
                        .and_drop(parse_literal(")")),
                )
                .map(wrap)
                .boxed(),
                // As in [`parse_wire_leaf`]: a word here is a wire type or nothing. `parse_identifier` failing on a non-identifier is what keeps the empty parameter list `() -> T` working — the arm is never reached at the `)`.
                (None, None) => commit(fail_from(
                    &start,
                    obtained_instead(wire_type_expected(), name),
                ))
                .boxed(),
            },
        )
        .parse(state)
}

/// What refuses `_` where a result's field is labelled: a tuple type reads `_` as no label, and a row's results are read by their labels alone.
const WIRE_FIELD_IS_LABELLED: &[&str] = &[
    "a result's field is read by its label, so `_` cannot stand for one",
    "write a name, as in `status: Nat`",
];

/// A field of a braced result as it is read: its label and type, beside the report that refuses the label as one an earlier field has, made where the label stands for [`wire_fields`] to raise.
type WireField = ((String, WireType), ParserError);

// The label of a result's field, read as a tuple type's is — `documentation/language.md` makes a tuple's labels part of its identity — so a name, no keyword and no `_`, each refused at the word: left to the declaration's type, the refusal is the elaborator's and holds no position.
//
// Inside a result's braces a word is a field's label or nothing, so one with no `:` after it is refused as a field, at the word, where a backtrack would leave the closing brace to name itself for a mistake about a field.
fn parse_wire_label<'a>(state: ParserState<'a>) -> Parsed<'a, (String, ParserError)> {
    mark()
        .and(parse_identifier_raw)
        .flat_map(|(start, word)| match word {
            "_" => commit(fail_from(&start, WIRE_FIELD_IS_LABELLED)).boxed(),
            word if is_reserved(word) => commit(fail_from(&start, reserved_keyword(word))).boxed(),
            word => look_ahead(parse_whitespace.and_keep(take_exact(":")))
                .or(commit(fail_from(
                    &start,
                    vec![
                        format!("`{word}` is read as a label and no `:` follows it"),
                        "a result's field is written `label: type`, as in `status: Nat`"
                            .to_string(),
                    ],
                )))
                .and_keep(refusal(
                    &start,
                    vec![
                        format!("`{word}` labels an earlier field"),
                        "a result names each of its fields once".to_string(),
                    ],
                ))
                .map(move |repeated| (word.to_string(), repeated))
                .boxed(),
        })
        .and_drop(parse_whitespace)
        .parse(state)
}

// One labelled field of a braced result: `status: Nat`. The label is kept as written, so nothing may invent one or reorder the field it names.
fn parse_wire_field<'a>(state: ParserState<'a>) -> Parsed<'a, WireField> {
    parse_wire_label
        .and_drop(parse_literal(":"))
        .and(commit(parse_wire_type))
        .map(|((label, repeated), type_)| ((label, type_), repeated))
        .parse(state)
}

// The results a braced field list denotes, in the order written, or the report of why it denotes none: a tuple type's labels are part of its identity, so this may not drop the label a single field carries, nor take a label twice. `start` is where the fields begin, so a field standing alone is refused where it is written.
fn wire_fields<'a>(start: &Mark, fields: Vec<WireField>) -> Boxed<'a, WireResults> {
    let mut read: Vec<(String, WireType)> = Vec::new();
    for ((label, type_), repeated) in fields {
        if read.iter().any(|(earlier, _)| *earlier == label) {
            return raise(repeated).boxed();
        }

        read.push((label, type_));
    }

    let mut read = read.into_iter();
    match (read.next(), read.next()) {
        (None, _) => pure(WireResults::none()).boxed(),
        // A row forwards one result through as itself, so `{x: T}` would name a one-field tuple no row can carry — and the label would be dropped rather than kept, which is a different type from the one written.
        (Some((label, _)), None) => fail_from(
            start,
            format!(
                "a result is spelled bare rather than in braces when there is one of it: write the type itself, not `{{{label}: …}}`"
            ),
        )
        .boxed(),
        (Some(first), Some(second)) => {
            pure(WireResults::record(first, second, read.collect())).boxed()
        }
    }
}

// What a call comes back with: a bare wire type, a braced field list naming the tuple type the row yields, or `Never`. Each form is told by how it begins, and past the arrow one stands or nothing does, so where none begins the refusal says what one is, rather than leaving the first alternative to name its brace.
fn parse_wire_return<'a>(state: ParserState<'a>) -> Parsed<'a, WireReturn> {
    parse_wire_record
        .map(WireReturn::Answers)
        .or(parse_wire_word)
        .or(commit(fail(wire_result_expected())))
        .parse(state)
}

// A braced result: `{}`, no result at all — the unit *type*, which is what a result position holds — or the fields of the tuple type the row yields. The brace discriminates it, so what follows commits.
fn parse_wire_record<'a>(state: ParserState<'a>) -> Parsed<'a, WireResults> {
    parse_literal("{")
        .and_keep(commit(
            mark()
                .and(sep_by0_trailing(parse_wire_field, || parse_literal(",")))
                // The list is judged once it is seen to close: before that, a field standing alone may be one whose separator is missing, which is the brace's to report.
                .and_drop(look_ahead(parse_literal("}")))
                .flat_map(|(start, fields)| wire_fields(&start, fields))
                .and_drop(parse_literal("}")),
        ))
        .parse(state)
}

// A return that is one word: `Never`, or a wire type. `Never` says the call does not return; it stands where a result does and is no wire type, so it stands in no operand, field or element. The word is looked at before either form reads it, so any other is the wire type's to read, and to refuse in its own sentence.
fn parse_wire_word<'a>(state: ParserState<'a>) -> Parsed<'a, WireReturn> {
    look_ahead(parse_identifier_raw)
        .or(pure(""))
        .flat_map(|word| match word == NEVER {
            true => parse_identifier.map(|_| WireReturn::Never).boxed(),
            false => parse_wire_type
                .map(WireResults::single)
                .map(WireReturn::Answers)
                .boxed(),
        })
        .parse(state)
}

// `(T, T, ...) -> R`: the operands a row takes, none included, and what its call answers. An operand is its wire type alone and so is a bare result, while a braced result names its fields, because a row of two or more results reaches the guest as a tuple type whose labels it projects by.
pub fn parse_wire_signature<'a>(state: ParserState<'a>) -> Parsed<'a, WireSignature> {
    parse_literal("(")
        .and_keep(sep_by0_trailing(parse_wire_type, || parse_literal(",")))
        .and_drop(parse_literal(")"))
        .and_drop(parse_literal("->"))
        .and(parse_wire_return)
        .map(|(params, returns)| WireSignature { params, returns })
        .parse(state)
}

// `foreign name(T, ...) -> R;` — a function with no body, bound to an implementation where the program is linked. The list follows the name as a function definition's does, with no colon: a row's signature is not its type.
pub fn parse_top_foreign<'a>(doc: Option<Doc>, vis_pub: bool) -> impl Parser<'a, TopItem> {
    parse_foreign_member::<Program>(doc, (), vis_pub).map(TopItem::Foreign)
}

/// A foreign row past its word: its name, its signature and the `;` after it.
pub fn parse_foreign_member<'a, D: Grammar>(
    doc: Option<Doc>,
    fields: D::Fields,
    vis_pub: bool,
) -> impl Parser<'a, TopForeign<D>> {
    D::declaring(
        fields,
        parse_wire_signature
            .and_drop(parse_terminator("a `foreign` declaration"))
            .and_drop(parse_whitespace),
    )
    .map(move |((core, label), signature)| TopForeign {
        doc: doc.clone(),
        core,
        vis_pub,
        label,
        signature,
    })
}

/// A `mod`, standing in `within` inline modules, its head begun at `start`.
pub fn parse_top_mod<'a>(
    doc: Option<Doc>,
    vis_pub: bool,
    start: Mark,
    within: usize,
) -> impl Parser<'a, TopItem> {
    // With room to recurse: a module's body reads items again, a module among them.
    move |state: ParserState<'a>| {
        recurse(|| {
            parse_declared_label
                .flat_map(move |label| {
                    take_exact("{")
                        .and_keep(commit(parse_module_body(start.clone(), within)))
                        .map(Some)
                        // A module whose body is a file ends at its name.
                        .or(pure(None))
                        // The span reaches back to the mark the dispatch took before `pub`, since the head it covers was consumed there.
                        .and(mark)
                        .map(move |(module, end)| {
                            TopItem::Mod(TopMod {
                                doc,
                                span: Some(start.to(&end)),
                                vis_pub,
                                label,
                                module,
                            })
                        })
                })
                .parse(state)
        })
    }
}

/// An inline module past its `{`, read item by item as a file is, to its `}`. The `}` of one left open is a broken item where it was owed, and what stands there is the module's neighbour. Nothing past the `{` fails the module, so the one around it reads none of its items again.
fn parse_module_body<'a>(start: Mark, within: usize) -> impl Parser<'a, Module> {
    move |state: ParserState<'a>| {
        let (mut items, state) = parse_past_brace(state)?;
        let (first, state) = mark().parse(state)?;
        let head = start.to(&first);
        let (read, state) = recover_until(
            || move |state: ParserState<'a>| parse_item_within(within + 1, state),
            || |state: ParserState<'a>| parse_module_end(&head, within, state),
            places_in_module,
        )
        .parse(state)?;
        items.extend(read);

        let state = match take_exact("}").parse(state) {
            Ok(((), state)) => {
                let (refused, state) = parse_past_brace(state)?;
                items.extend(refused);
                state
            }
            Err(error) => {
                let ((span, ()), state) = spanned(pure(())).parse(state)?;
                items.push(Recovered::Broken { error, span });
                state
            }
        };

        Ok((into_module(items), state))
    }
}

/// The blanks and comments past a brace of an inline module, each comment that cannot be read a broken item of the module.
fn parse_past_brace<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<Recovered<TopItem>>> {
    parse_whitespace_past_broken
        .map(|comments| {
            comments
                .into_iter()
                .filter_map(|comment| match comment {
                    Recovered::Item { .. } => None,
                    Recovered::Broken { error, span } => Some(Recovered::Broken { error, span }),
                })
                .collect()
        })
        .parse(state)
}

/// Where an inline module's items end: at its `}`, which is left to be read, where it was left open ([`left_open`]), and at the end of the input. The `}` is looked for first, so that a module whose items all stand where its first does counts none ahead.
fn parse_module_end<'a>(head: &Span, within: usize, state: ParserState<'a>) -> Parsed<'a, ()> {
    let closed = look_ahead(take_exact("}")).or(take_eof()).parse(state);
    match closed {
        Ok(closed) => Ok(closed),
        Err(error) => match left_open(head, within, state)? {
            (true, state) => Ok(((), state)),
            (false, _) => Err(error),
        },
    }
}

// Like `parse_name`, but additionally accepts an empty absolute path. The leading `/` is only consumed when followed by an identifier — so for `use /{X}` the path is empty-abs (consumes nothing) and `/` is left for `parse_use_group` to consume as its separator. Raw segments, and no trailing-whitespace consumption at all: the group separator follows the path tightly, so `use /std /{X}` is refused like any other whitespace inside a path.
pub fn parse_use_path<'a>(state: ParserState<'a>) -> Parsed<'a, Name> {
    spanned(
        take_exact("/")
            .and_keep(parse_segments)
            .map(|segments| (true, segments))
            .or(parse_segments.map(|segments| (false, segments)))
            .or(pure((true, Vec::new())))
            .flat_map(|(is_abs, segments)| name_from_segments(is_abs, segments)),
    )
    .map(|(span, name)| name.with_span(span))
    .parse(state)
}

pub fn parse_group_item<'a>(state: ParserState<'a>) -> Parsed<'a, GroupItem> {
    parse_keyword(Keyword::Mod)
        .and_keep(parse_declared_label)
        .map(GroupItem::Mod)
        .or(parse_keyword(Keyword::Let)
            .and_keep(parse_declared_label)
            .map(GroupItem::Let))
        .or(parse_declared_label.map(GroupItem::Both))
        .parse(state)
}

// The `{` is the prefix that discriminates a group, so the rest commits and owns its fault. Left recoverable, a missing `}` would fail here and fall through to `parse_use_group`'s last alternative, whose committed refusal outranks the offset — so a reader who forgot one brace would be told at length how to write the group already on their screen, with the caret on the `/` before it.
pub fn parse_brace_group<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<GroupItem>> {
    parse_literal("{")
        .and_keep(commit(
            sep_by0_trailing(parse_group_item, || parse_literal(",")).and_drop(parse_literal("}")),
        ))
        .parse(state)
}

pub fn parse_use_group<'a>(state: ParserState<'a>) -> Parsed<'a, UseGroup> {
    take_exact("/")
        .and_keep(parse_brace_group)
        .map(UseGroup::Named)
        .or(take_exact("/")
            .and_keep(parse_literal("*"))
            .map(|()| UseGroup::Glob))
        .parse(state)
}

// A `use` ends at its group, as an item that closes itself does. The span reaches back to the mark the dispatch took before `pub`, as a `mod`'s does, and is cut back to the group, over the blanks and comments its closer read on: it is what a report about the whole declaration underlines.
pub fn parse_top_use<'a>(vis_pub: bool, start: Mark) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        parse_use_path
            .and(parse_use_group)
            .and(ended)
            .and_drop(parse_whitespace)
            .map(move |((name, group), end)| {
                TopItem::Use(TopUse {
                    span: Some(start.to(&end)),
                    vis_pub,
                    name,
                    group,
                })
            })
            .parse(state)
    }
}

// A payload binder, plain or `@` (implicit at the constructor function): `m : Nat` (named) or, where plain, a bare type (positional). A payload is no other grammar's, so `use` is refused where it stands.
pub fn parse_induct_payload_field<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, CasePayloadParam<D>> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            Plicity::Witness => commit(fail_from(&start, PAYLOAD_TAKES_NO_USE)).boxed(),
            // A payload is no other grammar's, so a member its rule refuses is raised where it stands.
            Plicity::Explicit | Plicity::Implicit => raised(parse_declared_member(start, plicity))
                .map(move |(binder, type_)| CasePayloadParam {
                    plicity,
                    binder,
                    type_,
                })
                .boxed(),
        })
        .parse(state)
}

/// What refuses a constructor declared with no payload list.
const CASE_STATES_ITS_PAYLOAD: &[&str] = &[
    "a constructor is declared with its payload list, empty where it carries nothing",
    "write `| red()`",
];

pub fn parse_top_induct_case<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, TopCase<D>> {
    parse_doc
        .flat_map(|doc| {
            // As `parse_and_head` decides: a bar makes the block this case's, `and` or `pub` hand it to the group's next member, and anything else is nothing it may document.
            let bar = match &doc {
                None => parse_literal("|").boxed(),
                Some(doc) if text_after(doc).starts_with('|') => {
                    parse_literal("|").map_err(DOC_BEFORE_NOTHING).boxed()
                }
                // Recoverable: `and` hands the block to the group's next member, which reads it again.
                Some(doc) if Keyword::read(word_after(doc)) == Some(Keyword::And) => {
                    fail(DOC_BEFORE_NOTHING).boxed()
                }
                Some(_) => commit(fail(DOC_BEFORE_NOTHING)).boxed(),
            };

            // A bar in a case list begins a case and nothing else, so past it the case owns its diagnosis; recoverable, a case with no payload list would end the list before it and the list's `end` would complain at the bar.
            bar.and_keep(commit(
                parse_declared_label
                    .and(
                        parse_literal("(")
                            .map_err(CASE_STATES_ITS_PAYLOAD)
                            .and_keep(sep_by0_trailing(parse_induct_payload_field, || {
                                parse_literal(",")
                            }))
                            .and_drop(parse_literal(")")),
                    )
                    // The case target: `: (index-exprs)` — the terminal with its mandatory part (the inductive name and the parameters) elided. A colon after the payload begins a target and nothing else, so past it the target owns its diagnosis; backtracking to no target reported a target that failed to read as one never written.
                    .and(
                        parse_literal(":")
                            .and_keep(commit(
                                parse_literal("(")
                                    .and_keep(sep_by0_trailing(
                                        || parse_term::<D>,
                                        || parse_literal(","),
                                    ))
                                    .and_drop(parse_literal(")")),
                            ))
                            .map(Some)
                            .or(pure(None)),
                    ),
            ))
            .map(move |((label, payload), target)| TopCase {
                doc,
                label,
                payload,
                target,
            })
        })
        .parse(state)
}

// A declaration's parameter: `name : type`, `@name : type` to make it implicit at the type-constructor function (it is implicit at the value constructors either way — the mark's only job is the type constructor, where unmarked parameters are written out), or `use Concept(args)`, a premise the type names the dictionary of. A plain or `@` parameter is always named, `_` holding the place of a name nothing reads: the declaration's own types are what mention it.
pub fn parse_induct_param<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, FuncTypeParam<D>> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            // A declaration's parameter list is no other grammar's, so a refused premise is raised where it stands.
            Plicity::Witness => raised(parse_named_premise(start))
                .map(|(binder, type_)| FuncTypeParam {
                    plicity: Plicity::Witness,
                    binder,
                    type_,
                })
                .boxed(),
            Plicity::Explicit | Plicity::Implicit => parse_named_member
                .map(move |(slot, type_)| FuncTypeParam {
                    plicity,
                    binder: Some(slot),
                    type_,
                })
                .boxed(),
        })
        .parse(state)
}

// A declaration's parameter list, or none. After a declaration's name a `(` opens its parameters and nothing else, so the list commits there: a member that is not one is reported where it stands, rather than as the `:` the head would read next had no list been written.
fn parse_declaration_params<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Vec<FuncTypeParam<D>>> {
    parse_literal("(")
        .and_keep(commit(
            sep_by1_trailing(parse_induct_param, || parse_literal(","))
                .and_drop(parse_literal(")")),
        ))
        .or(pure(vec![]))
        .parse(state)
}

// A head index-telescope entry: `n : Nat`, its word under what Curios/Core's decorator states of its binder, or a bare `Nat`. The name is documentary (and a dependency hook for later entries) — never in scope in the cases — so it is optional, and an index is always written, so a mark is refused where it stands.
pub fn parse_induct_index<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, InductIndex<D>> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            Plicity::Explicit => raised(parse_declared_member(start, plicity)).boxed(),
            Plicity::Implicit | Plicity::Witness => {
                commit(fail_from(&start, INDEX_TAKES_NO_MARK)).boxed()
            }
        })
        .parse(state)
}

/// A parsed inductive head arity: the index telescope (each binder optionally named) and the sort it lands in.
type InductArity<D> = (Vec<InductIndex<D>>, bool, Term<D>);

/// A declaration-local result sort, with an independent representation visibility marker. This parser is deliberately not used for ordinary sort positions: `pub Type` and `pub Prop` are not terms.
fn parse_representation_sort<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, (bool, Term<D>)> {
    parse_pub.and(D::parse_result_sort).parse(state)
}

// The head's arity after the `:` — either an index telescope landing in a sort, `(n : Nat) -> Prop`, or a bare sort, `Prop`. The sort is mandatory: an index telescope must state where it lands (`-> Sort`), and a sortless head is a parse error, never an implicit `Type`.
pub fn parse_induct_arity<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, InductArity<D>> {
    parse_literal("(")
        .and_keep(sep_by0_trailing(parse_induct_index, || parse_literal(",")))
        .and_drop(parse_literal(")"))
        .and(parse_literal("->").and_keep(parse_representation_sort))
        .map(|(indices, (rep_pub, sort))| (indices, rep_pub, sort))
        .or(parse_representation_sort.map(|(rep_pub, sort)| (Vec::new(), rep_pub, sort)))
        .parse(state)
}

/// Why `case` of the family `label`, whose head declares `indices` indices, states the wrong index target, where it does.
fn target_refused<D: Dialect>(case: &TopCase<D>, label: &Label, indices: usize) -> Option<String> {
    let tag = &case.label;

    match (&case.target, indices) {
        (None, 0) => None,
        (None, _) => Some(format!(
            "case `{tag}` of indexed inductive `{label}` must state its index target: `{tag}(...) : (...)`"
        )),
        (Some(_), 0) => Some(format!(
            "case `{tag}` states an index target, but inductive `{label}` declares no indices"
        )),
        (Some(target), _) if target.len() != indices => Some(format!(
            "case `{tag}` of inductive `{label}` states {} index expression(s), but the head declares {indices}",
            target.len(),
        )),
        (Some(_), _) => None,
    }
}

pub fn parse_top_induct_body<'a, D: Grammar>(
    doc: Option<Doc>,
    fields: D::Fields,
    vis_pub: bool,
) -> impl Parser<'a, TopInduct<D>> {
    move |state: ParserState<'a>| {
        D::declaring(
            fields.clone(),
            parse_declaration_params
                // The head's arity: `: (n : Nat) -> Prop` or `: Prop`. The sort is required — there is no implicit `Type`.
                .and(parse_literal(":").and_keep(parse_induct_arity))
                .and(many0(parse_top_induct_case)),
        )
        .flat_map(
            move |((core, label), ((params, (indices, rep_pub, result_sort)), cases))| {
                // Targets are required on every case iff the head declares indices, with arity equal to the index telescope's. A case that states another is refused at its own label, under the family's name, which its head has declared.
                let refused = cases
                    .iter()
                    .find_map(|case| Some((case, target_refused(case, &label, indices.len())?)));
                if let Some((case, refusal)) = refused {
                    let at = case
                        .label
                        .span()
                        .expect("a case's label is read from its text");
                    return tagging(Some(label.to_string()), commit(fail_at(at, refusal))).boxed();
                }

                pure(TopInduct {
                    word: WordAt::default(),
                    doc: doc.clone(),
                    core,
                    vis_pub,
                    rep_pub,
                    label,
                    params,
                    indices,
                    result_sort,
                    cases,
                })
                .boxed()
            },
        )
        .parse(state)
    }
}

pub fn parse_top_induct<'a>(doc: Option<Doc>, vis_pub: bool) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        parse_top_induct_body::<Program>(doc.clone(), (), vis_pub)
            .flat_map(|first| {
                // Named for the head's family, as a `let` group is for its first member — the `end` included.
                let tag = first.label.to_string();
                tagging(
                    Some(tag),
                    many0(|| {
                        parse_and_head::<Program>.flat_map(|head| {
                            parse_top_induct_body::<Program>(head.doc, (), head.vis_pub).map(
                                move |member| TopInduct {
                                    word: WordAt::at(head.word.clone()),
                                    ..member
                                },
                            )
                        })
                    })
                    .and_drop(parse_keyword(Keyword::End)),
                )
                .map(move |rest| (first, rest))
            })
            .map(|(first, rest)| TopItem::Induct(iter::once(first).chain(rest).collect()))
            .parse(state)
    }
}

/// A universe sort: exactly `Type` or `Prop`. The result sort of a struct or an inductive head is always one of these two — the only universes — so the sort position parses this targeted form rather than a generic `parse_term`. A generic term parser is both too loose and, for a struct, greedily eats the `{` opening the field block.
pub fn parse_sort<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_prop.or(parse_type).parse(state)
}

// One field of a `struct`: its documentation comment, then its mark and the Σ-type field grammar, which is what follows `@` as it is what a plain field is. A structure's field list is no other grammar's, so a `use` member is refused where it stands. A documentation comment before the closing brace documents nothing and says so.
fn parse_struct_field<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, StructField<D>> {
    parse_doc
        .flat_map(|doc| {
            documented(&doc, not_ahead("}"))
                .and_keep(mark().and(parse_mark))
                .flat_map(|(start, plicity)| match plicity {
                    Plicity::Witness => {
                        commit(fail_from(&start, STRUCT_FIELD_TAKES_NO_USE)).boxed()
                    }
                    // A hidden field is written under its name, which `_` is not: a field's label is what a projection reads it by.
                    Plicity::Explicit | Plicity::Implicit => parse_field_member
                        .flat_map(move |param| match (plicity, param.label()) {
                            (Plicity::Implicit, None) => {
                                commit(fail_from(&start, HIDDEN_FIELD_IS_NAMED)).boxed()
                            }
                            _ => pure((plicity, param)).boxed(),
                        })
                        .boxed(),
                })
                .map(move |(plicity, param)| StructField {
                    doc,
                    plicity,
                    param,
                })
        })
        .parse(state)
}

/// What refuses a structure whose fields follow its head with no sort between them.
const STRUCTURE_STATES_ITS_SORT: &[&str] = &[
    "a structure states its sort before its fields",
    "write `struct Point: Type { … }`, or `: Prop` for a proposition",
];

/// What refuses a concept whose fields follow its head with no sort between them.
const CONCEPT_STATES_ITS_SORT: &[&str] = &[
    "a concept states its sort before its fields",
    "write `concept Shape(A: Type): Type { … }`",
];

// One structure of a `struct` item, after its `pub` and keyword: the name, the parameters, the result sort with its own `pub`, and the fields.
pub fn parse_struct_member<'a, D: Grammar>(
    doc: Option<Doc>,
    fields: D::Fields,
    vis_pub: bool,
) -> impl Parser<'a, TopStruct<D>> {
    move |state: ParserState<'a>| {
        D::declaring(
            fields.clone(),
            parse_declaration_params
                // The result sort: `: Type` or `: Prop` after the parameters. Required.
                .and(
                    parse_literal(":")
                        .map_err(STRUCTURE_STATES_ITS_SORT)
                        .and_keep(parse_representation_sort),
                )
                .and_drop(parse_literal("{"))
                .and(sep_by0_trailing(parse_struct_field, || parse_literal(",")))
                .and_drop(parse_literal("}")),
        )
        .map(
            move |((core, label), ((params, (rep_pub, result_sort)), members))| TopStruct {
                word: WordAt::default(),
                doc: doc.clone(),
                core,
                vis_pub,
                rep_pub,
                label,
                params,
                result_sort,
                fields: members,
            },
        )
        .parse(state)
    }
}

// A `struct` item: one structure, or a `struct A … and B …` group whose fields name one another. Each member takes its own `pub`, before `struct` for the first and before `and` for the rest.
pub fn parse_top_struct<'a>(doc: Option<Doc>, vis_pub: bool) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        parse_struct_member::<Program>(doc.clone(), (), vis_pub)
            .flat_map(|first| {
                let tag = first.label.to_string();
                tagging(
                    Some(tag),
                    many0(|| {
                        parse_and_head::<Program>.flat_map(|head| {
                            parse_struct_member::<Program>(head.doc, (), head.vis_pub).map(
                                move |member| TopStruct {
                                    word: WordAt::at(head.word.clone()),
                                    ..member
                                },
                            )
                        })
                    }),
                )
                .map(move |rest| (first, rest))
            })
            .map(|(first, rest)| iter::once(first).chain(rest).collect())
            .map(TopItem::Struct)
            .parse(state)
    }
}

// A concept field: `label : term`, the signature sugar `label(params) -> term` — kept as written in the AST node (`func_params`); `into_core` undoes the sugar (mirroring top-level `let`'s function sugar) — or `use Concept(args)`, a superclass edge, whose type must be a concept application, checked at lowering. A method takes no mark.
pub fn parse_concept_field<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, ConceptField<D>> {
    let method = D::parse_fields
        .and(parse_declared_label)
        .and(
            sugar::<D, _>(
                parse_literal("(")
                    .and_keep(sep_by0_trailing(parse_func_type_param, || {
                        parse_literal(",")
                    }))
                    .and_drop(parse_literal(")"))
                    .and_drop(parse_literal("->"))
                    // Past the arrow the list is this sugar's, so a member it refuses is its own to report.
                    .flat_map(members),
            )
            // As in `parse_tuple_type_field`: past the `->` or the `:` a type must follow, so the refusal is this one rather than the `}` the field list falls back to.
            .and(commit(parse_term::<D>))
            .map(
                |(params, output): (D::Sugar<Vec<FuncTypeParam<D>>>, Term<D>)| {
                    (Some(params), output)
                },
            )
            .or(parse_literal(":")
                .and_keep(commit(parse_term::<D>))
                .map(|type_| (None, type_))),
        )
        .map(
            |((core, label), (func_params, type_)): ((D::Fields, Label), _)| ConceptField {
                doc: None,
                plicity: Plicity::Explicit,
                binder: Some(Slot::Binder(Binder { core, label })),
                func_params,
                type_,
            },
        );

    // A concept's field list is no other grammar's, so a refused edge or a marked method is raised where it stands.
    let field = mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            Plicity::Witness => raised(parse_named_premise(start))
                .map(|(binder, type_)| ConceptField {
                    doc: None,
                    plicity: Plicity::Witness,
                    binder,
                    func_params: None,
                    type_,
                })
                .boxed(),
            Plicity::Implicit => commit(fail_from(&start, CONCEPT_FIELD_TAKES_NO_IMPLICIT)).boxed(),
            Plicity::Explicit => method.boxed(),
        });

    // The documentation comment is read first, and a field's spellings then share it; one before the closing brace documents nothing and says so.
    parse_doc
        .flat_map(|doc| {
            documented(&doc, not_ahead("}"))
                .and_keep(field)
                .map(move |field| ConceptField { doc, ..field })
        })
        .parse(state)
}

// One concept of a `concept` item, after its `pub` and keyword — the struct member's shape with concept fields.
//
// Like `test`, `concept` stays a contextual word everywhere else, and the label is how far that reaches: `concept Name` is two names in a row and so no term at all, so past the label the rest commits and reports its own fault, which is what lets the item loop recover past a broken concept.
pub fn parse_concept_member<'a, D: Grammar>(
    doc: Option<Doc>,
    fields: D::Fields,
    vis_pub: bool,
) -> impl Parser<'a, TopConcept<D>> {
    move |state: ParserState<'a>| {
        D::declaring(
            fields.clone(),
            commit(
                parse_declaration_params
                    // The representation sort: `: pub Type`, `: Type`, `: pub Prop`, or `: Prop` after the parameters. Required, like a struct's.
                    .and(
                        parse_literal(":")
                            .map_err(CONCEPT_STATES_ITS_SORT)
                            .and_keep(parse_representation_sort),
                    )
                    .and_drop(parse_literal("{"))
                    .and(sep_by0_trailing(parse_concept_field, || parse_literal(",")))
                    .and_drop(parse_literal("}")),
            ),
        )
        .map(
            move |((core, label), ((params, (rep_pub, result_sort)), members))| TopConcept {
                word: WordAt::default(),
                doc: doc.clone(),
                core,
                vis_pub,
                rep_pub,
                label,
                params,
                result_sort,
                fields: members,
            },
        )
        .parse(state)
    }
}

// A `concept` item: one concept, or a `concept A … and B …` group whose method types name one another's dictionaries. Each member takes its own `pub`, as a `struct` group's do.
pub fn parse_top_concept<'a>(
    doc: Option<Doc>,
    vis_pub: bool,
    word: Span,
) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        parse_concept_member::<Program>(doc.clone(), (), vis_pub)
            .map(|first| TopConcept {
                word: WordAt::at(word.clone()),
                ..first
            })
            .flat_map(|first| {
                let tag = first.label.to_string();
                tagging(
                    Some(tag),
                    many0(|| {
                        parse_and_head::<Program>.flat_map(|head| {
                            parse_concept_member::<Program>(head.doc, (), head.vis_pub).map(
                                move |member| TopConcept {
                                    word: WordAt::at(head.word.clone()),
                                    ..member
                                },
                            )
                        })
                    }),
                )
                .map(move |rest| (first, rest))
            })
            .map(|(first, rest)| iter::once(first).chain(rest).collect())
            .map(TopItem::Concept)
            .parse(state)
    }
}

// A witness field: `label = term`, or the definition sugar `label(params) => term` — the tuple-field grammar with the label mandatory, kept as written in the AST node (`func_params`); `into_core` undoes the sugar. A witness entry has no positional form for its prefix to fall back to, so once its label and `(` are read the rest is the sugar's, and a member its list refuses or a list it cannot close is refused where it fails rather than at the label, as what the body's list expects next.
pub fn parse_witness_field<'a>(state: ParserState<'a>) -> Parsed<'a, WitnessField> {
    parse_written_word
        .and(
            parse_literal("(")
                .and_keep(commit(
                    sep_by0_trailing(parse_func_pattern_param, || parse_literal(","))
                        .and_drop(parse_literal(")"))
                        .flat_map(members)
                        .and_drop(parse_literal("=>")),
                ))
                .map(Some)
                .or(parse_field_equals.map(|()| None)),
        )
        // As in `parse_tuple_field`: past the `=` the implementation must follow, so a mistake in it is the diagnosis rather than the `}` the entry list falls back to. A method written with its parameters is a function, whose body may be a chain.
        .flat_map(|(label, func_params)| {
            let value = match func_params {
                Some(_) => commit(parse_body).boxed(),
                None => commit(parse_term).boxed(),
            };
            value.map(move |value| ((label.clone(), func_params.clone()), value))
        })
        .map(
            |((label, func_params), value): ((Label, _), _)| WitnessField {
                label,
                func_params,
                value,
            },
        )
        .parse(state)
}

/// What refuses a `use` entry in a witness body.
const WITNESS_NEVER_FILLS_A_SUPERCLASS: &[&str] = &[
    "a witness never writes a superclass slot",
    "resolution fills it, so every path to the superclass finds the one registered witness",
];

// A witness-body entry is an implementation field. A concept literal also admits a `use <term>` fill for one of the concept's `use`-marked fields; a witness does not, because a registered witness carrying a superclass other than the registered one answers `==` one way through the table and another way through its own projection. The word is read and refused by name rather than left to fail as a missing label, which would say nothing about why.
fn parse_witness_entry<'a>(state: ParserState<'a>) -> Parsed<'a, WitnessField> {
    mark()
        .and_drop(parse_keyword(Keyword::Use))
        .flat_map(|start| commit(fail_from(&start, WITNESS_NEVER_FILLS_A_SUPERCLASS)))
        .or(parse_witness_field)
        .parse(state)
}

// One witness: `Concept(args) { … }`, or `(params) => Concept(args) { … }` with a nonempty telescope. The separator makes the parameterized form's terminal concept application explicit; an empty telescope must use the bare form instead. The brace block holds the entries, or `..` alone — the derived form, whose body the compiler writes — and either may follow either head. `..` is no entry: nothing stands beside it, and past it the block closes.
fn parse_witness_member<'a>(doc: Option<Doc>) -> impl Parser<'a, TopWitness> {
    move |state: ParserState<'a>| {
        parse_literal("(")
            .and_keep(sep_by1_trailing(parse_func_sugar_param, || {
                parse_literal(",")
            }))
            .and_drop(parse_literal(")"))
            .and_drop(parse_literal("->"))
            // Past the separator this is a witness's telescope, so a member it refuses is its own to report.
            .flat_map(members)
            .or(pure(vec![]))
            .and(mark().and(parse_name))
            // Past the concept's name this is a witness and nothing else, so the fall-through ends here as `test`'s ends at its label. `satisfy Name` is two names in a row and so no term, and the call `satisfy(…)` the dispatch keeps this arm recoverable for never reaches this point: its argument list is no telescope, and a `(` is no name.
            .and(commit(
                parse_literal("(")
                    .and_keep(sep_by0_trailing(parse_apply_argument, || {
                        parse_literal(",")
                    }))
                    // Marked at the parenthesis, before the whitespace after it: where the written head ends.
                    .and(take_exact(")").and_keep(mark).and_drop(parse_whitespace))
                    .map(Some)
                    .or(pure(None))
                    .and(
                        parse_literal("{").and_keep(
                            parse_literal("..")
                                .and_keep(commit(parse_literal("}")))
                                .map(|()| None)
                                .or(sep_by0_trailing(parse_witness_entry, || parse_literal(","))
                                    .and_drop(parse_literal("}"))
                                    .map(Some)),
                        ),
                    ),
            ))
            .map(move |((params, (start, concept)), (args, body))| {
                let (args, head) = match args {
                    Some((args, closed)) => (Some(args), Some(start.to(&closed))),
                    None => (None, concept.span().cloned()),
                };

                TopWitness {
                    word: WordAt::default(),
                    doc,
                    params,
                    concept,
                    args,
                    head,
                    body,
                }
            })
            .parse(state)
    }
}

/// What refuses a `pub` on a witness, wherever in a group it is written.
const WITNESS_NEVER_PUB: &[&str] = &[
    "a witness is never `pub`",
    "it is reached by resolution, not by name",
];

// A witness declaration is anonymous: `satisfy Concept(args) { … }`, or a group `satisfy C(A) { … } and D(B) { … }` of witnesses that resolve through one another. The keyword is *not* a commit point: `satisfy` is contextual, so a program's tail may call a function of that name, and the dispatch keeps this arm recoverable for it. A witness has no `pub`, so neither does an `and` member, and one written here is refused by name as a test's is.
pub fn parse_top_witness<'a>(
    doc: Option<Doc>,
    vis_pub: bool,
    word: Span,
) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        // The item declares no name, so a failure anywhere in it is named for none, whatever a `let` within a body said of its own.
        tagging(
            None,
            match vis_pub {
                true => fail(WITNESS_NEVER_PUB).boxed(),
                false => pure(()).boxed(),
            }
            .and_keep(parse_witness_member(doc.clone()))
            .map(|first| TopWitness {
                word: WordAt::at(word.clone()),
                ..first
            })
            .and(many0(|| {
                parse_and_head::<Program>.flat_map(|head| match head.vis_pub {
                    true => fail(WITNESS_NEVER_PUB).boxed(),
                    false => parse_witness_member(head.doc)
                        .map(move |member| TopWitness {
                            word: WordAt::at(head.word.clone()),
                            ..member
                        })
                        .boxed(),
                })
            }))
            .map(|(first, rest)| iter::once(first).chain(rest).collect())
            .map(TopItem::Witness),
        )
        .parse(state)
    }
}

/// The words that head a top-level item, in the order a refusal lists them, a `pub` standing before any of them.
pub const ITEM_HEADS: [Keyword; 9] = [
    Keyword::Mod,
    Keyword::Use,
    Keyword::Concept,
    Keyword::Satisfy,
    Keyword::Test,
    Keyword::Let,
    Keyword::Induct,
    Keyword::Struct,
    Keyword::Foreign,
];

/// What a head that names no item reports. Lists the heads rather than the offending word alone, because the reader's next question is what they were allowed to write.
fn not_a_top_level_item() -> Vec<String> {
    let heads = ITEM_HEADS.map(|head| format!("`{}`", head.spelling()));
    vec!["expected: a top-level item".to_string(), one_of(heads)]
}

/// One top-level item, dispatched on the head it begins with.
///
/// **A dispatch rather than nine ordered alternatives, because the heads are disjoint.** Every item is led by one word, so a choice chain would re-read the same optional `pub` and identifier once per arm and then report whichever arm happened to read furthest — which, since [`parse_keyword`] rejects only *after* consuming the identifier, is always the first, so every unrecognized head would blame `mod`. Reading the head once and switching on it makes the arm that owns the diagnosis the arm that produced it.
///
/// **A head commits when it is reserved and cannot begin a term**, which is exactly `mod`, `use`, `induct`, `struct` and `foreign`. Nothing else may be written in their place, so once one is read its arm owns the error and [`commit`] stops an enclosing choice from backtracking into a vaguer one.
///
/// **The other four fall through, and the language decides which.** A failure inside one of these arms backtracks like any other, which is what lets the item loop end and a program's tail begin where an item does not. `concept`, `satisfy` and `test` are contextual words — `documentation/language.md` keeps them ordinary identifiers outside a declaration position, so one of them here may really be a program's tail calling a function of that name. `let` is reserved but shared with the term grammar: a top-level `let` requires an annotation, and `let x = 1; tail` has to fall through to a local `let`. It falls through only as far as the `=`: past `let name : T =` the local reading is the same text failing the same way, so the body commits and a broken body is the item's own diagnosis, which is what lets the item loop recover past it. An unrecognized head is recoverable for the same reason — it is how the item loop terminates before a program's tail begins.
///
/// **How far the fall-through reaches is the arm's to say, and `test` says: as far as the label.** The rest of the grammar catches the prefix that discriminates an alternative and lets the tail commit — `parse_func` catches `(…) =>` and reports a broken body itself. `test` may be a program's tail, but `test name` is two names in a row and so no term at all, so [`parse_top_test`] lets its own refusal backtrack no further than the label and this arm hands it the item uncaught: past the label, a mistake inside a test is the diagnosis. `concept` and `satisfy` end theirs inside themselves for the same reason. Neither can end it at the keyword — `satisfy (…) -> …` and a call `satisfy(…)` share their next token — so each commits at the first point its own grammar could be nothing else: `satisfy` at the concept's name, since `satisfy Name` is two names in a row and a `(` is no name, and `concept` at its label, since `concept Name` is two names in a row too.
///
/// **A `pub` in front makes every arm commit, because it removes the fall-through those refusals stay recoverable for.** `pub` is a keyword, so no term begins with one: after reading it there is no tail for a failed item to become, and an unrecognized head after it names no item rather than ending the item loop. Leaving those arms recoverable would throw the diagnosis away where it matters most. A module keeps it, committed or not, as a broken item's — nothing else may stand there (`parse_module_items`, `module.rs`) — but an entrypoint's grammar runs `parse_term` instead, which tries a local `let` at the `pub`, fails one token in, and wins [`Parser::or`]'s furthest-failure tie-break over the real error the arm has just let backtrack. Every mistake inside a `pub let` in a program would then report that the keyword `let` was expected and `pub` obtained, and the refusals `parse_top_witness` and `parse_top_test` write by hand for a `pub` they cannot accept would never reach a reader.
///
/// **A documentation comment in front makes every arm commit too, and for the same reason.** Once a `---` block is read there is nothing else it can be: a program's tail is not documented, an unrecognized head after it names no item, and the block itself is the diagnosis. The head is then read committed as well, so a block at the end of a file reports itself rather than the item loop's generic end.
pub fn parse_top_item<'a>(state: ParserState<'a>) -> Parsed<'a, TopItem> {
    parse_item_within(0, state)
}

/// [`parse_top_item`] for an item standing in `within` inline modules.
fn parse_item_within<'a>(within: usize, state: ParserState<'a>) -> Parsed<'a, TopItem> {
    parse_doc
        .flat_map(|doc| {
            let head = parse_pub.and(spanned(parse_identifier_raw));
            let head = match &doc {
                Some(_) => commit(head.map_err(DOC_BEFORE_NOTHING)).boxed(),
                None => head.boxed(),
            };

            mark()
                .and(head)
                .flat_map(move |(start, (vis_pub, (word, head)))| {
                    // Recoverable only where a failed item may still be a program's tail, which a `pub` or a documentation comment rules out.
                    let documented = doc.is_some();
                    let fallible = |parser: Boxed<'a, TopItem>| match vis_pub || documented {
                        true => commit(parser).boxed(),
                        false => parser,
                    };

                    // The head is read *raw*, so an unrecognized one is reported against the word itself rather than wherever the whitespace after it ended — which for a one-word line is the next line, or end of input. Every arm therefore consumes that whitespace itself.
                    let body = match Keyword::read(head) {
                        Some(Keyword::Mod) => {
                            commit(parse_top_mod(doc, vis_pub, start, within)).boxed()
                        }
                        Some(Keyword::Use) => match documented {
                            true => commit(fail(DOC_BEFORE_USE)).boxed(),
                            false => commit(parse_top_use(vis_pub, start)).boxed(),
                        }
                        .boxed(),
                        Some(Keyword::Induct) => commit(parse_top_induct(doc, vis_pub)).boxed(),
                        Some(Keyword::Struct) => commit(parse_top_struct(doc, vis_pub)).boxed(),
                        Some(Keyword::Foreign) => commit(parse_top_foreign(doc, vis_pub)).boxed(),
                        Some(Keyword::Concept) => {
                            fallible(parse_top_concept(doc, vis_pub, word).boxed())
                        }
                        Some(Keyword::Satisfy) => {
                            fallible(parse_top_witness(doc, vis_pub, word).boxed())
                        }
                        // The fall-through ends at the label, so this arm hands the item over uncaught rather than through `fallible`, whose commitment reaches past it. A `pub` commits the whole arm, which `parse_top_test` refuses by name.
                        Some(Keyword::Test) => match (documented, vis_pub) {
                            (true, _) => commit(fail(DOC_BEFORE_TEST)).boxed(),
                            (false, true) => commit(parse_top_test(vis_pub, word)).boxed(),
                            (false, false) => parse_top_test(vis_pub, word).boxed(),
                        }
                        .boxed(),
                        Some(Keyword::Let) => fallible(parse_top_let(doc, vis_pub).boxed()),
                        _ => {
                            return fallible(
                                fail_from(
                                    &start,
                                    match documented {
                                        true => Stated::from(DOC_BEFORE_NOTHING),
                                        false => Stated::from(not_a_top_level_item()),
                                    },
                                )
                                .boxed(),
                            );
                        }
                    };

                    parse_whitespace.and_keep(body).boxed()
                })
        })
        .parse(state)
}
