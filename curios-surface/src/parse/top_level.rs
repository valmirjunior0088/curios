use {
    super::{
        CONCEPT_FIELD_TAKES_NO_IMPLICIT, DECLARATION_HEADS, DEFINITION_HAS_A_NAME, Grammar,
        HIDDEN_FIELD_IS_NAMED, INDEX_TAKES_NO_MARK, METHOD_HAS_A_NAME, PAYLOAD_TAKES_NO_USE,
        STRUCT_FIELD_TAKES_NO_USE, members, name_from_segments, parse_apply_argument,
        parse_declared_member, parse_def_signature, parse_field_equals, parse_field_member,
        parse_func_pattern_param, parse_func_sugar_param, parse_func_type_param, parse_identifier,
        parse_keyword, parse_label, parse_literal, parse_mark, parse_name, parse_named_member,
        parse_named_premise, parse_prop, parse_segments, parse_terminator, parse_type,
        parse_word_raw, path_beside, raised, refuse_juxtaposed_term, refuse_past_a_name,
        refuse_unnameable, sugar, token_beside,
    },
    crate::{
        Binder, CasePayloadParam, ConceptField, DOC_BEFORE_NOTHING, Dialect, Doc, FuncTypeParam,
        GroupItem, InductIndex, Label, Module, Name, Program, Slot, StructField, Term, TopCase,
        TopConcept, TopDef, TopForeign, TopInduct, TopItem, TopMod, TopStruct, TopTest, TopUse,
        TopWitness, UseGroup, WitnessField, WordAt, into_module, left_open, listed, parse_body,
        parse_declared_label, parse_doc, parse_identifier_raw, parse_term, parse_whitespace,
        parse_whitespace_past_broken, places_in_module, reserved_keyword, text_after, wire_words,
    },
    curios_abi::{NEVER, WireLeaf, WireResults, WireReturn, WireSignature, WireType},
    curios_common::{Keyword, Plicity, Span, is_identifier_char, is_reserved, nearest, recurse},
    curios_parse::{
        Boxed, Mark, Parsed, Parser, ParserError, ParserState, Recovered, ahead, commit, ended,
        fail, fail_at, fail_from, look_ahead, many0, mark, not_ahead, pure, raise, recover_until,
        refusal, sep_by0_trailing, sep_by1_trailing, spanned, standing, tagging, take_eof,
        take_exact, uncommit,
    },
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

/// A `def` past its word: its name and its signature.
pub fn parse_def_member<'a, D: Grammar>(
    doc: Option<Doc>,
    fields: D::Fields,
    vis_pub: bool,
) -> impl Parser<'a, TopDef<D>> {
    D::declaring(fields, parse_def_signature::<D>).map(move |((core, label), signature)| TopDef {
        doc: doc.clone(),
        core,
        vis_pub,
        label,
        signature,
    })
}

// `_` where a definition is named, which may have been written for what it checks alone.
fn refuse_nameless_definition<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(spanned(parse_word_raw))
        .map(Some)
        .or(pure(None))
        .flat_map(|read| match read {
            Some((span, "_")) => fail_at(&span, DEFINITION_HAS_A_NAME).boxed(),
            _ => pure(()).boxed(),
        })
        .parse(state)
}

// A `def`, closed by its `;`.
pub fn parse_top_def<'a>(doc: Option<Doc>, vis_pub: bool) -> impl Parser<'a, TopItem> {
    move |state: ParserState<'a>| {
        refuse_nameless_definition
            .and_keep(parse_def_member::<Program>(doc.clone(), (), vis_pub).or(
                refuse_past_a_name::<_, Program>("`:` and a type, or `(` and parameters"),
            ))
            .flat_map(|item| {
                // The item declares what its head declared, so the `;` it owes is named for that.
                let tag = item.label.to_string();
                tagging(
                    Some(tag),
                    parse_terminator("a `def`").and_drop(parse_whitespace),
                )
                .map(move |()| item.clone())
            })
            .map(TopItem::Def)
            .parse(state)
    }
}

/// The words a wire type is one of, which the refusal of anything else names.
fn wire_type_expected() -> Vec<String> {
    vec![
        "expected: a wire type".to_string(),
        listed("one of", wire_words()),
    ]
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
        listed("one of", leaves),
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
    format!("`{word}` is written with its element type: `{word}({example})`")
}

/// What refuses a result that no form of one begins.
fn wire_result_expected() -> Vec<String> {
    vec![
        "expected: a wire result".to_string(),
        "it is a wire type, or labelled ones in braces, or `{}` for none".to_string(),
        format!("`{NEVER}` says that the call does not return"),
    ]
}

// A `List` or `Option` element type — the wire grammar minus `List` and `Option` themselves. Splitting it out of `parse_wire_type` is what makes `List(List(T))` and `Option(List(T))` unwritable: codegen forces and embeds exactly one level at the host boundary, so a second one would silently hand the host rope structs instead of flat arrays.
fn parse_wire_leaf<'a>(state: ParserState<'a>) -> Parsed<'a, WireLeaf> {
    refuse_qualified_wire_name
        .and_keep(mark().and(parse_identifier.map_err(wire_leaf_expected())))
        .flat_map(|(start, name)| match WireLeaf::read(name) {
            Some(leaf) => pure(leaf).boxed(),
            // A word read here is an element type or nothing, so the refusal commits and is the diagnosis.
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
                // A word that takes an element is read, so its element follows or nothing does.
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
// Inside a result's braces a word is a field's label or nothing, so one with no `:` after it is refused as a field, at the word.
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
            vec![
                "a single result is written without braces".to_string(),
                format!("write the type alone, rather than `{{{label}: …}}`"),
            ],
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
    Program::declaring((), past_signature(parse_wire_signature)).map(
        move |(((), label), signature)| {
            TopItem::Foreign(TopForeign {
                doc,
                vis_pub,
                label,
                signature,
            })
        },
    )
}

/// What a `foreign` states past its name, as `signature` reads it, and the `;` after it: the wire's words in a program, and Core's types in Curios/Core.
pub fn past_signature<'a, T: 'a>(signature: impl Parser<'a, T>) -> impl Parser<'a, T> {
    signature
        .and_drop(parse_terminator("a `foreign` declaration"))
        .and_drop(parse_whitespace)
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
        .or(parse_keyword(Keyword::Def)
            .and_keep(parse_declared_label)
            .map(GroupItem::Def))
        .or(refuse_let_import)
        .or(parse_declared_label.map(GroupItem::Both))
        .parse(state)
}

/// A `let` in a group, refused by name at the word: what it would import is a value, which a `def` declares.
fn refuse_let_import<'a>(state: ParserState<'a>) -> Parsed<'a, GroupItem> {
    look_ahead(parse_keyword(Keyword::Let))
        .and_keep(mark())
        .and_drop(take_exact(Keyword::Let.spelling()))
        .flat_map(|start| {
            commit(fail_from(
                &start,
                &[
                    "a `let` binds in a block or a guard, and imports nothing",
                    "a value is imported by the word that declares it, as in `def List`",
                ],
            ))
        })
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
    "a constructor is declared with a payload list, empty or not",
    "write `| red()`",
];

pub fn parse_top_induct_case<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, TopCase<D>> {
    parse_doc
        .flat_map(|doc| {
            // A bar makes the block this case's, and anything else is nothing it may document.
            let bar = match &doc {
                None => parse_literal("|").boxed(),
                Some(doc) if text_after(doc).starts_with('|') => {
                    parse_literal("|").map_err(DOC_BEFORE_NOTHING).boxed()
                }
                Some(_) => commit(fail(DOC_BEFORE_NOTHING)).boxed(),
            };

            bar.and_keep(
                parse_declared_label
                    .and(
                        parse_literal("(")
                            .map_err(CASE_STATES_ITS_PAYLOAD)
                            .and_keep(sep_by0_trailing(parse_induct_payload_field, || {
                                parse_literal(",")
                            }))
                            .and_drop(parse_literal(")")),
                    )
                    // The case target: `: (index-exprs)` — the terminal with its mandatory part (the inductive name and the parameters) elided. A target that fails to read is told where it does, whatever may stand where none is written.
                    .and(
                        parse_literal(":")
                            .and_keep(
                                parse_literal("(")
                                    .and_keep(sep_by0_trailing(
                                        || parse_term::<D>,
                                        || parse_literal(","),
                                    ))
                                    .and_drop(parse_literal(")")),
                            )
                            .map(Some)
                            .or(pure(None)),
                    ),
            )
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
fn target_refused<D: Dialect>(
    case: &TopCase<D>,
    label: &Label,
    indices: usize,
) -> Option<Vec<String>> {
    let tag = &case.label;

    match (&case.target, indices) {
        (None, 0) => None,
        (None, _) => Some(vec![
            "a case of an indexed family states its index target".to_string(),
            format!("write `{tag}(...) : (...)`"),
        ]),
        (Some(_), 0) => Some(vec![
            format!("the family `{label}` declares no indices"),
            format!("so its case `{tag}` states no index target"),
        ]),
        (Some(target), _) if target.len() != indices => Some(vec![
            format!("indices the family `{label}` declares: {indices}"),
            format!("indices its case `{tag}` states: {}", target.len()),
        ]),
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
                .and(many0(parse_top_induct_case))
                // Read before a case is judged against the head: until the `end`, the last case may still state its target.
                .and_drop(parse_keyword(Keyword::End)),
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
            .map(TopItem::Induct)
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

// A structure, after its `pub` and keyword: the name, the parameters, the result sort with its own `pub`, and the fields.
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

// A `struct` item, closed by its brace.
pub fn parse_top_struct<'a>(doc: Option<Doc>, vis_pub: bool) -> impl Parser<'a, TopItem> {
    parse_struct_member::<Program>(doc, (), vis_pub).map(TopItem::Struct)
}

// A concept field: `label : term`, the signature sugar `label(params) -> term` — kept as written in the AST node (`func_params`); `into_core` undoes the sugar (mirroring a `def`'s function sugar) — or `use Concept(args)`, a superclass edge, whose type must be a concept application, checked at lowering. A method takes no mark.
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

// A concept, after its `pub` and keyword — the struct member's shape with concept fields.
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

// A `concept` item, closed by its brace.
pub fn parse_top_concept<'a>(
    doc: Option<Doc>,
    vis_pub: bool,
    word: Span,
) -> impl Parser<'a, TopItem> {
    parse_concept_member::<Program>(doc, (), vis_pub).map(move |item| {
        TopItem::Concept(TopConcept {
            word: WordAt::at(word.clone()),
            ..item
        })
    })
}

// A witness field: `label = term`, or the definition sugar `label(params) => term` — the tuple-field grammar with the label mandatory, kept as written in the AST node (`func_params`); `into_core` undoes the sugar. A witness entry has no positional form for its prefix to fall back to, so once its label and `(` are read the rest is the sugar's, and a member its list refuses or a list it cannot close is refused where it fails rather than at the label, as what the body's list expects next.
pub fn parse_witness_field<'a>(state: ParserState<'a>) -> Parsed<'a, WitnessField> {
    let introducer = parse_literal("(").or(parse_field_equals);

    commit(refuse_unnameable(METHOD_HAS_A_NAME, introducer))
        .and_keep(parse_label)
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
    "resolution fills it with the one registered witness",
    "every path to the superclass then finds the same one",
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
fn parse_witness<'a>(doc: Option<Doc>) -> impl Parser<'a, TopWitness> {
    move |state: ParserState<'a>| {
        parse_literal("(")
            .and_keep(sep_by1_trailing(parse_func_sugar_param, || {
                parse_literal(",")
            }))
            // Committed: each argument of a call `satisfy(…)`, which may end a program, has been read above as a member.
            .and_drop(commit(parse_literal(")")))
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
                                .and_keep(parse_literal("}"))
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

/// What refuses a `pub` on a witness.
const WITNESS_NEVER_PUB: &[&str] = &[
    "a witness is never `pub`",
    "it is reached by resolution, not by name",
];

// A witness declaration is anonymous: `satisfy Concept(args) { … }`. The keyword is *not* a commit point: `satisfy` is contextual, so a program's tail may call a function of that name, and the dispatch keeps this arm recoverable for it. A witness has no `pub`, and one written here is refused by name as a test's is.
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
            .and_keep(parse_witness(doc.clone()))
            .map(|item| TopWitness {
                word: WordAt::at(word.clone()),
                ..item
            })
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
    Keyword::Def,
    Keyword::Induct,
    Keyword::Struct,
    Keyword::Foreign,
];

/// The heads there are, told where none is written: the reader's next question is what they were allowed to write.
fn not_a_top_level_item() -> Vec<String> {
    let heads = ITEM_HEADS.map(|head| format!("`{}`", head.spelling()));
    vec![
        "expected: a top-level item".to_string(),
        listed("a declaration begins with", heads),
    ]
}

/// The head that `word`, which is none, is nearest to, `pub` among them, which stands before one.
fn nearest_head(word: &str) -> Option<Keyword> {
    let heads = ITEM_HEADS.into_iter().chain([Keyword::Pub]);

    nearest(word, heads.map(Keyword::spelling)).and_then(Keyword::read)
}

/// What `word`, which heads no item, reports, `rest` being what stands past it: the head it was most likely written for, which is `use` where a path stands beside it, since a path follows no other, and the heads there are where none is near.
fn heads_no_item(word: &str, rest: &str) -> Vec<String> {
    let meant = match path_beside(rest) {
        true => Some(Keyword::Use),
        false => nearest_head(word),
    };

    match meant {
        Some(head) => vec![
            format!("`{word}` begins no declaration"),
            format!("did you mean `{}`?", head.spelling()),
        ],
        None => not_a_top_level_item(),
    }
}

/// What a `let` reports where an item is due: which words head one, and what each of the two words is for.
fn let_declares_nothing() -> Vec<String> {
    let mut said = not_a_top_level_item();
    said.extend([
        "a value or a function is declared by `def`".to_string(),
        "a `let` binds a pattern, in a block or in a guard".to_string(),
    ]);

    said
}

/// A `let` where an item is due, from `start`: refused at the word, as the item it would have been, so that a use of the name it binds is no second mistake. The word after it is that name where what follows is what follows one; past anything else it may be the wrong word, as `mut` is, and what the item lost says the rest ([`Lost`](crate::Lost)).
fn refuse_let<'a>(start: Mark) -> impl Parser<'a, TopItem> {
    look_ahead(uncommit(
        parse_whitespace.and_keep(parse_label).and(ahead()),
    ))
    .map(|(name, rest)| {
        let named = standing(rest).starts_with([':', '(', '=']) && name.as_str() != "_";

        named.then(|| name.to_string())
    })
    .or(pure(None))
    .flat_map(move |name| tagging(name, fail_from(&start, let_declares_nothing())))
}

/// A word that heads no item, as a program's final term may open with one: refused where a second word or a path stands beside it on its line, since no term goes on so. It was written for a head where what is beside it is a path or a word only a declaration opens with, or where it is itself near to one ([`heads_no_item`]); any other word stands there as a second term does.
///
/// A final term that opens on a quotient whose divisor touches its `/`, as `total /count`, is told so too: its reader wrote what a path is written like.
pub fn parse_opening_word<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    mark()
        .and(parse_word_raw)
        .and(ahead())
        .flat_map(|((start, word), rest)| {
            let beside = token_beside(rest);
            let named = beside.starts_with(is_identifier_char);
            let declares =
                Keyword::read(beside).is_some_and(|word| DECLARATION_HEADS.contains(&word));
            let headed = path_beside(rest) || declares || named && nearest_head(word).is_some();

            match headed {
                true => fail_from(&start, heads_no_item(word, rest)).boxed(),
                false if named => parse_whitespace
                    .and_drop(refuse_juxtaposed_term::<Program>)
                    .boxed(),
                false => pure(()).boxed(),
            }
        })
        .parse(state)
}

/// One top-level item, dispatched on the head it begins with.
///
/// **A dispatch rather than nine ordered alternatives, because the heads are disjoint.** Every item is led by one word, so a choice chain would re-read the same optional `pub` and identifier once per arm and then report the first of them, since each misses its keyword at one place: every unrecognized head would blame `mod`. Reading the head once and switching on it makes the arm that owns the diagnosis the arm that produced it.
///
/// **A head commits when it is reserved and cannot begin a term**, which is exactly `mod`, `use`, `def`, `induct`, `struct` and `foreign`. Nothing else may be written in their place, so once one is read its arm owns the error and [`commit`] stops an enclosing choice from backtracking into a vaguer one.
///
/// **The other three fall through, and the language decides which.** A failure inside one of these arms backtracks like any other, which is what lets the item loop end and a program's tail begin where an item does not. `concept`, `satisfy` and `test` are contextual words — `documentation/language.md` keeps them ordinary identifiers outside a declaration position, so one of them here may really be a program's tail calling a function of that name. An unrecognized head is recoverable for the same reason — it is how the item loop terminates before a program's tail begins — and so is a `let`, which opens a tail and heads no item.
///
/// **How far the fall-through reaches is the arm's to say, and `test` says: as far as the label.** The rest of the grammar catches the prefix that discriminates an alternative and lets the tail commit — `parse_func` catches `(…) =>` and reports a broken body itself. `test` may be a program's tail, but `test name` is two names in a row and so no term at all, so [`parse_top_test`] lets its own refusal backtrack no further than the label and this arm hands it the item uncaught: past the label, a mistake inside a test is the diagnosis. `concept` and `satisfy` end theirs inside themselves for the same reason. Neither can end it at the keyword — `satisfy (…) -> …` and a call `satisfy(…)` share their next token — so each commits at the first point its own grammar could be nothing else: `satisfy` at the concept's name, since `satisfy Name` is two names in a row and a `(` is no name, and `concept` at its label, since `concept Name` is two names in a row too.
///
/// **A `pub` in front makes every arm commit, because it removes the fall-through those refusals stay recoverable for.** `pub` is a keyword, so no term begins with one: after reading it there is no tail for a failed item to become, and an unrecognized head after it names no item rather than ending the item loop. Leaving those arms recoverable would cost a program every item after a mistake. A module keeps the failure, committed or not, as a broken item's — nothing else may stand there (`parse_module_items`, `module.rs`) — but in an entrypoint an uncommitted one ends the item loop for a tail that cannot begin with the `pub`: the mistake would still be told, and nothing written after it would be read.
///
/// **A documentation comment in front makes every arm commit too, and for the same reason.** Once a `---` block is read there is nothing else it can be: a program's tail is not documented, an unrecognized head after it names no item, and the block itself is the diagnosis. The head is then read committed as well, so a block at the end of a file reports itself rather than the item loop's generic end.
pub fn parse_top_item<'a>(state: ParserState<'a>) -> Parsed<'a, TopItem> {
    parse_item_within(0, state)
}

/// [`parse_top_item`] for an item standing in `within` inline modules.
fn parse_item_within<'a>(within: usize, state: ParserState<'a>) -> Parsed<'a, TopItem> {
    parse_doc
        .flat_map(|doc| {
            let head = parse_pub.and(spanned(parse_word_raw));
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
                        Some(Keyword::Def) => commit(parse_top_def(doc, vis_pub)).boxed(),
                        Some(Keyword::Let) => {
                            return fallible(refuse_let(start).boxed());
                        }
                        _ if documented => {
                            return fallible(fail_from(&start, DOC_BEFORE_NOTHING).boxed());
                        }
                        _ => {
                            return fallible(
                                ahead()
                                    .flat_map(move |rest| {
                                        fail_from(&start, heads_no_item(head, rest))
                                    })
                                    .boxed(),
                            );
                        }
                    };

                    parse_whitespace.and_keep(body).boxed()
                })
        })
        .parse(state)
}
