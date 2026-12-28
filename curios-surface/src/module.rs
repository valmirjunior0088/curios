use {
    super::{
        Argument, CoreFile, Dialect, FuncParam, FuncSugarParam, FuncTypeParam, ITEM_HEADS,
        Intrinsic, Label, LetSignature, Lost, Name, PARSE, Program, Slot, Subterm, Term, Tuple,
        TupleType, TupleTypeParam, WordAt, WrittenIn, parse_body, parse_file_head,
        parse_let_opening, parse_opening_word, parse_optional_term, parse_program_end,
        parse_top_item, places_past, signature_type,
    },
    curios_abi::WireSignature,
    curios_common::{Keyword, Plicity, Report, Source, Span, is_identifier_char, recurse},
    curios_parse::{
        Parsed, Parser, ParserError, ParserState, Ran, Recovered, ahead, contested, fail, pure,
        recover, recover_until, run_parser, settled, standing, take_eof,
    },
    curios_tracing::profile,
    std::{iter, path::Path, str::FromStr, sync::Arc},
};

/// A documentation comment: the `---` block written on the lines immediately above a declaration, a constructor, a field or a concept method, attached by the parser to what it documents. A plain `-- ` comment is not syntax and lives beside the module; this is syntax and lives in it, which is what lets the formatter print it back where it was written and a generator read it off the tree.
///
/// The span runs from the block's first `---` to where the documented head begins, past the whitespace and plain comments between — two positions the formatter marks, so a plain comment written above the block is paid above it and one written between the block and its declaration is paid between them. Like every span it is excluded from equality, and `None` on a tree built without source.
#[derive(Debug, Clone)]
pub struct Doc {
    /// One entry per `---` line, holding the text after `--- ` verbatim; an empty entry is a paragraph break, written as a bare `---`.
    pub lines: Vec<String>,
    pub span: Option<Span>,
}

impl PartialEq for Doc {
    fn eq(&self, other: &Self) -> bool {
        self.lines == other.lines
    }
}

/// A `mod` declaration: `module` is `Some` for an inline body (`mod m { … }`) and `None` for the file-backed form (`mod m`), whose body module discovery loads through the active `RootSource` (`curios-module`). The span locates a failed load at the declaration that requested it; like `Term`'s, it is excluded from `PartialEq`. The documentation comment above a `mod` documents the module it declares, which is the one place a module's prose lives.
#[derive(Debug, Clone)]
pub struct TopMod {
    pub doc: Option<Doc>,
    pub span: Option<Span>,
    pub vis_pub: bool,
    pub label: Label,
    pub module: Option<Module>,
}

impl PartialEq for TopMod {
    fn eq(&self, other: &Self) -> bool {
        self.doc == other.doc
            && self.vis_pub == other.vis_pub
            && self.label == other.label
            // With room to recurse: a module is written in a module as deep as its program nests them.
            && recurse(|| self.module == other.module)
    }
}

/// One name in a `use` group, carrying which namespace the writer pinned: `mod x` (child module only), `let x` (binding only), or bare `x` (`Both`). Modules and bindings occupy separate namespaces, so one label can name both; a bare item imports whichever exist, requiring at least one.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub enum GroupItem {
    Mod(Label),
    Def(Label),
    Both(Label),
}

impl GroupItem {
    pub fn label(&self) -> &Label {
        match self {
            GroupItem::Mod(label) | GroupItem::Def(label) | GroupItem::Both(label) => label,
        }
    }
}

impl TopUse {
    /// Place this declaration in `source` — see [`Name::rebase`].
    pub fn rebase(&mut self, source: &Arc<Source>) {
        if let Some(span) = &mut self.span {
            span.source = Arc::clone(source);
        }
        self.name.rebase(source);
        if let UseGroup::Named(items) = &mut self.group {
            for item in items {
                match item {
                    GroupItem::Mod(label) | GroupItem::Def(label) | GroupItem::Both(label) => {
                        label.rebase(source)
                    }
                }
            }
        }
    }
}

/// The tail of a `use` path: a braced list of named items (`use m/{a, mod b}`) or the glob `use m/*`, which imports everything the module publicly exposes.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub enum UseGroup {
    Named(Vec<GroupItem>),
    Glob,
}

/// A `use` declaration: imports the `group`'s items from the module `name` names into the local scope at its own source position (scoping is point-of-use, not file-wide). `pub use` additionally re-exports the items from the declaring module — that interface effect is computed in resolution's fixed point, separately from the lexical one. The span covers the whole declaration, `use` through `;`, and is excluded from `PartialEq` as `TopMod`'s is.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct TopUse {
    pub span: Option<Span>,
    pub vis_pub: bool,
    pub name: Name,
    pub group: UseGroup,
}

impl PartialEq for TopUse {
    fn eq(&self, other: &Self) -> bool {
        self.vis_pub == other.vis_pub && self.name == other.name && self.group == other.group
    }
}

/// A top-level `let`, in Curios/Core a member of a group of them too: a plain label, never a destructuring pattern, and a signature whose type annotation the parser makes mandatory at top level.
#[derive(Debug, Clone, PartialEq)]
pub struct TopDef<D: Dialect = Program> {
    pub doc: Option<Doc>,
    pub core: D::Head,
    pub vis_pub: bool,
    pub label: Label,
    pub signature: LetSignature<D>,
}

/// A `foreign` declaration: a function with no body, answered where the program is linked rather than by a Curios definition. It is written as one, `foreign frobnicate(Nat, Bytes) -> Nat;`, its operands and its result read by the wire's own grammar — a closed vocabulary, not ordinary Curios types — so there is no name resolution to do. No colon stands between the name and the list: what follows a colon is a name's type, and a row's signature is not its type, whose result is an `Io`.
#[derive(Debug, Clone, PartialEq)]
pub struct TopForeign {
    pub doc: Option<Doc>,
    pub vis_pub: bool,
    pub label: Label,
    pub signature: WireSignature,
}

/// One payload binder of an `induct` case. The name is optional (`success(A)` stays positional); it is required when a later payload type or the case target mentions the binder. `plicity` is plain or `@` — implicit at the value-constructor function, written under its name (`cons(@m : Nat, …)`, `m` recoverable from a later payload's type) or under `_` (`at(n : Nat, @_ : Holds(0 < n))`); the parser refuses `use` here. Erasure is sort-driven, so no per-field mark is kept.
#[derive(Debug, Clone, PartialEq)]
pub struct CasePayloadParam<D: Dialect = Program> {
    pub plicity: Plicity,
    /// What stands before the member's `:`, as [`FuncTypeParam::binder`](crate::FuncTypeParam) does, or `None` where the member is written as its type alone.
    pub binder: Option<Slot<D>>,
    pub type_: Term<D>,
}

impl<D: Dialect> CasePayloadParam<D> {
    /// The name this member binds, where it is written under one.
    pub fn label(&self) -> Option<&Label> {
        self.binder.as_ref().and_then(Slot::label)
    }
}

/// One entry of an `induct` head's index telescope: what stands before its `:`, as [`FuncTypeParam::binder`](crate::FuncTypeParam) does, or `None` where the entry is its type alone, and its type.
pub type InductIndex<D = Program> = (Option<Slot<D>>, Term<D>);

/// One value constructor of an `induct` declaration: a tag label, its payload telescope (see [`CasePayloadParam`]), and — for an indexed family — the `target` pinning which indices this constructor produces.
#[derive(Debug, Clone, PartialEq)]
pub struct TopCase<D: Dialect = Program> {
    pub doc: Option<Doc>,
    /// The constructor's name, carrying the span of the word alone. A case is reached as a path segment (`Color/red`), so this is a declaring position: it refuses a keyword, and a refusal about it — a repeated case, above all — points at the word.
    pub label: Label,
    pub payload: Vec<CasePayloadParam<D>>,
    /// The parenthesized index expressions after the payload — the case's terminal `: Vec(T, Nat/succ(m))` with the mandatory part elided to `: (Nat/succ(m))`. Present iff the inductive head declares indices.
    pub target: Option<Vec<Term<D>>>,
}

/// An `induct` declaration: one inductive family — a parameter telescope, an index telescope with its result sort, and the value-constructor cases. Lowering registers the family and derives its type-constructor function, which declares one value-constructor function per case, made of the family's entry where it is read; see the field docs for the plicity and dependency rules each part obeys.
#[derive(Debug, Clone, PartialEq)]
pub struct TopInduct<D: Dialect = Program> {
    pub doc: Option<Doc>,
    pub core: D::Head,
    pub vis_pub: bool,
    /// Whether construction and elimination are available outside the exact declaring module. Written as `pub` immediately before the result sort.
    pub rep_pub: bool,
    pub label: Label,
    /// The parameters of the type constructor's function type, and written as one's are: a named plain or `@` parameter, or a `use` premise, which has no name. A plain or `@` parameter is *implicit* on every value constructor regardless of its mark (the desugar applies those marks), with the call-site `@` available to supply one positionally when wanted. On the type-constructor function a parameter is *explicit* by default (types are written out); a declaration-site `@` makes it implicit there too (`induct Eq(@A : Type) : (x : A, y : A)` — `A` is recoverable from the indices, so types are written `Eq()(x, y)`). A `use` parameter is a witness slot at both: the type names the dictionary resolution found for it, and a value constructor finds the same one.
    pub params: Vec<FuncTypeParam<D>>,
    /// The head's index telescope, `induct Vec(T : Type) : (n : Nat)`. Names are optional and documentary — needed only when a later index's type depends on an earlier one; they are *not* in scope in the cases.
    pub indices: Vec<InductIndex<D>>,
    /// The arity's result sort — `Type` or `Prop`. Written after the index telescope (`: (n : Nat) -> Prop`) or in its place when there are no indices (`: Prop`), and never left out.
    pub result_sort: Term<D>,
    pub cases: Vec<TopCase<D>>,
}

/// One field of a `struct` declaration: its mark, the Σ-type field it is written as, and the documentation comment above it. Wrapped rather than fields on [`TupleTypeParam`], because a tuple type's fields are never documented and take no mark, and a slot that only one of a type's two grammars can fill is a slot every reader of the other must ignore.
#[derive(Debug, Clone, PartialEq)]
pub struct StructField<D: Dialect = Program> {
    pub doc: Option<Doc>,
    /// Plain or `@`: a hidden field is left out of a literal and filled as a call's omitted `@` argument is. Never `use` — a structure's premise is a parameter.
    pub plicity: Plicity,
    pub param: TupleTypeParam<D>,
}

/// A `struct` declaration: a nominal record. `vis_pub` is the outer `pub` (the type-former's visibility); `rep_pub` is the declaration-local `pub` before the result sort (representation exported wherever the type name is visible). The two markers are orthogonal; every combination is legal. `params` are written exactly like an inductive's; `fields` reuse the Σ-type field grammar (label optional, like tuple-type fields).
#[derive(Debug, Clone, PartialEq)]
pub struct TopStruct<D: Dialect = Program> {
    pub doc: Option<Doc>,
    pub core: D::Head,
    pub vis_pub: bool,
    pub rep_pub: bool,
    pub label: Label,
    pub params: Vec<FuncTypeParam<D>>,
    /// The result sort — `Type` or `Prop`, written `: Sort` after the parameters, and never left out.
    pub result_sort: Term<D>,
    pub fields: Vec<StructField<D>>,
}

/// One field of a `concept` declaration: a method, or a `use`-prefixed superclass edge, whose type must elaborate to a concept application.
#[derive(Debug, Clone, PartialEq)]
pub struct ConceptField<D: Dialect = Program> {
    pub doc: Option<Doc>,
    /// Plain for a method, `use` for a superclass edge, which is the field telescope's witness member.
    pub plicity: Plicity,
    /// What stands before the field's `:`. A method's name, carrying the span of the word alone, as [`TopCase::label`] does and for the same reasons — a field is reached as a path segment (`Show/show`). A superclass edge has none in a program, which reaches it by resolution; in Curios/Core, where a binder is a variable, it is the word a later field reads it by, or `_` where none does and its decorator states something of its binder.
    pub binder: Option<Slot<D>>,
    /// `Some` for the signature sugar `label(params) -> type_` — the written parameter list, kept verbatim so the printer round-trips it. `into_core` undoes the sugar, lowering the field as `label : (params) -> type_` (see `ConceptField::desugared_type`). Never set on a superclass edge.
    pub func_params: Option<D::Sugar<Vec<FuncTypeParam<D>>>>,
    pub type_: Term<D>,
}

impl<D: Dialect> ConceptField<D> {
    /// Whether this field is a superclass edge rather than a method.
    pub fn is_super(&self) -> bool {
        self.plicity == Plicity::Witness
    }

    /// The field's name, where it is written under one.
    pub fn label(&self) -> Option<&Label> {
        self.binder.as_ref().and_then(Slot::label)
    }
}

impl ConceptField {
    /// The field's type with the signature sugar undone: the written type when the field is plain, the Π-type `(params) -> type_` when it was written `label(params) -> type_`.
    pub fn desugared_type(&self) -> Term {
        match &self.func_params {
            Some(params) => signature_type(self.label(), params, &self.type_),
            None => self.type_.clone(),
        }
    }
}

/// A `concept` declaration: a record-shaped interface. It lowers to a nominal structure and a concept-registry entry.
#[derive(Debug, Clone, PartialEq)]
pub struct TopConcept<D: Dialect = Program> {
    /// Where the `concept` heading the item was read.
    pub word: WordAt,
    pub doc: Option<Doc>,
    pub core: D::Head,
    pub vis_pub: bool,
    /// Representation visibility, independent from `vis_pub` (the name's): `: pub Type` is transparent, `: Type` is sealed — witnesses and dictionary literals only in the declaring module, exactly like a private-representation struct.
    pub rep_pub: bool,
    pub label: Label,
    /// Written as a `struct`'s are.
    pub params: Vec<FuncTypeParam<D>>,
    pub result_sort: Term<D>,
    pub fields: Vec<ConceptField<D>>,
}

/// One implementation field of a `witness` declaration: `label = value`, or the definition sugar `label(params) => value` — the [`TupleField`](crate::TupleField) grammar with the label mandatory. The sugar is kept verbatim (the printer round-trips it); `into_core` undoes it when it builds the desugared struct literal.
#[derive(Debug, Clone, PartialEq)]
pub struct WitnessField {
    pub label: Label,
    pub func_params: Option<Vec<FuncParam>>,
    pub value: Term,
}

/// A `witness` declaration: a registered inhabitant of a concept. Witnesses are anonymous — they are only ever reached through resolution (or an explicit `use <term>` carrying an ordinary value), so there is no name and no `pub`. The declaration desugars to a compiler-named top-level definition, named for what it witnesses, `/m/witness~/C(Key)` (`curios_core`'s `witness.rs`), and registered in the program-wide witness table; diagnostics identify it by concept, key, and declaring module. Surface syntax writes a nonempty telescope as `satisfy (tele) -> C(args) { … }`; the telescope admits only `@` and `use` parameters (explicit binders are rejected at lowering). `concept`/`args` are the witnessed concept application — an application like any other, so its arguments take the marks a call's do — which is the witness's declared type and what its body is checked against. The body is written, or `..` alone as `satisfy C(args) { .. }` — the derived form, whose body the compiler writes.
#[derive(Debug, Clone)]
pub struct TopWitness {
    /// Where the `satisfy` heading the item was read.
    pub word: WordAt,
    pub doc: Option<Doc>,
    pub params: Vec<FuncSugarParam>,
    pub concept: Name,
    /// The concept's argument list where one was written: `None` for a bare concept name, and the empty list for `C()`, the application with nothing written.
    pub args: Option<Vec<Argument>>,
    /// Where the witnessed concept application was written, from the concept's name through the parenthesis that closes its arguments, or the name alone where it takes none: what a refusal about the witness points at, a witness having no name of its own. Excluded from `PartialEq`, as a `Term`'s span is.
    pub head: Option<Span>,
    /// The written fields, or `None` for the derived form. A body holds implementation fields and nothing else: the concept's `use`-marked (superclass) positions are never written in a witness, so resolution fills each one and every path to a superclass finds the one registered witness.
    pub body: Option<Vec<WitnessField>>,
}

impl PartialEq for TopWitness {
    fn eq(&self, other: &Self) -> bool {
        self.doc == other.doc
            && self.params == other.params
            && self.concept == other.concept
            && self.args == other.args
            && self.body == other.body
    }
}

/// A `test` declaration: `test name => body;` — a named description of type `/std/Test`, taking no parameters. It is not function sugar, though it lowers to a `() -> Test({})` thunk: only the selected test's body is forced.
#[derive(Debug, Clone, PartialEq)]
pub struct TopTest<D: Dialect = Program> {
    /// Where the `test` heading the item was read.
    pub word: WordAt,
    pub core: D::Head,
    pub label: Label,
    pub body: Term<D>,
}

/// One top-level item of a module, one variant per declaration keyword, and one declaration each: which of them need one another is found where they are elaborated, never written.
#[derive(Debug, Clone, PartialEq)]
pub enum TopItem {
    Mod(TopMod),
    Use(TopUse),
    Def(TopDef),
    Induct(TopInduct),
    Struct(TopStruct),
    Concept(TopConcept),
    Witness(TopWitness),
    Foreign(TopForeign),
    Test(TopTest),
    Broken(TopBroken),
}

/// An item the parser could not read, or the text of a module that begins none: what it reported, the text it skipped to resume past it, and the name its head declared where the head parsed that far. Kept in the list rather than beside it so the module is an honest record of the file — every consumer says what it does with one, lowering registers the name so a reference to it resolves and is withheld rather than reported unbound, and nothing that reaches erasure ever holds one. See `Module::parse` for what recovers, and what refuses instead.
#[derive(Debug, Clone)]
pub struct TopBroken {
    pub span: Span,
    /// Why the text is no item, what a reading that keeps none refuses with.
    pub error: ParserError,
    /// `None` when the head did not parse as far as a name, for a `mod`, which declares a scope rather than a binding, and for a `satisfy`, which declares no name.
    pub declares: Option<Label>,
    /// What it may have declared that nothing says.
    pub lost: Lost,
}

// One text read from one offset breaks one way, so the error tells no two broken items apart that the span does not.
impl PartialEq for TopBroken {
    fn eq(&self, other: &Self) -> bool {
        self.span == other.span && self.declares == other.declares
    }
}

impl TopBroken {
    /// The text the item stood in, verbatim — what a printer shows for it, since there is no tree to print.
    pub fn text(&self) -> &str {
        &self.span.source.text()[self.span.start..self.span.end]
    }
}

/// An item of a program, where its final term may stand too: a word that heads no item is declined for that term to read, where a module's reading refuses it by name. What wanted an item there would otherwise be told over the term, which is what the program still owes.
///
/// Text neither reading opens is broken where it stands, and the items after it are read ([`contested`]): a `let` that opens as no definition and as no local `let` does ([`parse_let_opening`]), and a word that heads no item with a second beside it ([`parse_opening_word`]). A `let` that opens as a local one is the final term's, whatever breaks past its opening.
fn parse_program_item<'a>(state: ParserState<'a>) -> Parsed<'a, TopItem> {
    const DECLINED: &str = "expected: a top-level item";

    let (rest, state) = ahead().parse(state)?;
    let token = standing(rest);

    match Keyword::read(token) {
        Some(Keyword::Let) => contested(parse_top_item, parse_let_opening::<Program>).parse(state),
        Some(word) if word == Keyword::Pub || ITEM_HEADS.contains(&word) => parse_top_item(state),
        _ if !token.starts_with(is_identifier_char) => parse_top_item(state),
        Some(_) => fail(DECLINED).parse(state),
        None => contested(fail(DECLINED), parse_opening_word).parse(state),
    }
}

/// The items a program opens with, read past each broken one ([`recover`]) up to the text that begins none, where its final term may stand; or refused at the first broken one, when `strict`.
fn parse_items<'a>(strict: bool) -> impl Parser<'a, Vec<Recovered<TopItem>>> {
    recover(parse_program_item, places_past).flat_map(move |items| settled(whole(items, strict)))
}

/// A module's items, which are all its text holds: text that begins none is a broken one, and the reading goes on past it to the end of the input ([`recover_until`]); or refused at the first broken one, when `strict`.
fn parse_module_items<'a>(strict: bool) -> impl Parser<'a, Vec<Recovered<TopItem>>> {
    recover_until(parse_top_item, take_eof, places_past)
        .flat_map(move |items| settled(whole(items, strict)))
}

/// `items` or, when `strict`, the first broken one's own error: the whole-or-nothing reading `str::parse` gives.
fn whole(
    items: Vec<Recovered<TopItem>>,
    strict: bool,
) -> Result<Vec<Recovered<TopItem>>, ParserError> {
    let refused = match strict {
        true => broken(&items).into_iter().next(),
        false => None,
    };

    match refused {
        Some(error) => Err(error),
        None => Ok(items),
    }
}

/// Each broken item's own error, an inline module's among them, in the order the items stand.
fn broken(recovered: &[Recovered<TopItem>]) -> Vec<ParserError> {
    let mut errors = Vec::new();
    for item in recovered {
        match item {
            Recovered::Broken { error, .. } => errors.push(error.clone()),
            Recovered::Item { item, .. } => broken_within(item, &mut errors),
        }
    }

    errors
}

/// The report of each of `errors`, items broken by one mistake telling it once: a value left out is read on into the item after it, so both fail where that one does.
fn told_once<'a>(errors: impl Iterator<Item = &'a ParserError>) -> Vec<Report> {
    let mut reports = errors.map(ParserError::report).collect::<Vec<_>>();
    reports.dedup();

    reports
}

fn broken_within(item: &TopItem, errors: &mut Vec<ParserError>) {
    match item {
        TopItem::Broken(broken) => errors.push(broken.error.clone()),
        TopItem::Mod(TopMod {
            module: Some(module),
            ..
        }) => recurse(|| {
            for item in &module.items {
                broken_within(item, errors);
            }
        }),
        TopItem::Mod(TopMod { module: None, .. })
        | TopItem::Use(_)
        | TopItem::Def(_)
        | TopItem::Induct(_)
        | TopItem::Struct(_)
        | TopItem::Concept(_)
        | TopItem::Witness(_)
        | TopItem::Foreign(_)
        | TopItem::Test(_) => {}
    }
}

/// Whether the text `module` was read from ends in a broken item, its own or that of an inline module it ends in: what was skipped may hold a program's final term.
fn ends_broken(module: &Module) -> bool {
    let mut module = module;
    loop {
        match module.items.last() {
            Some(TopItem::Broken(TopBroken { span, .. })) => {
                return span.end == span.source.text().len();
            }
            Some(TopItem::Mod(TopMod {
                module: Some(inner),
                ..
            })) => module = inner,
            Some(_) | None => return false,
        }
    }
}

/// The recovered list as a module, a broken item carried as [`TopItem::Broken`], each item with the text its parse consumed.
pub fn into_module(recovered: Vec<Recovered<TopItem>>) -> Module {
    let mut first = None;
    let (items, spans) = recovered
        .into_iter()
        .map(|item| match item {
            Recovered::Item { item, span } => {
                first.get_or_insert(span.start);
                (item, span)
            }
            Recovered::Broken { error, span } => (
                TopItem::Broken(TopBroken {
                    lost: Lost::beside(&error, &span, *first.get_or_insert(span.start)),
                    declares: error.tagged().map(Label::from),
                    error,
                    span: span.clone(),
                }),
                span,
            ),
        })
        .unzip();

    Module { items, spans }
}

/// A parsed module body: its top-level items in source order — an order that matters, since `use` scoping is point-of-use and the flat items leave the lowering in it. Parsed via `FromStr`, loaded from disk through `curios-module`'s `RootSource`, or built synthetically (the embedded `sys` prelude).
#[derive(Debug, Clone)]
pub struct Module {
    pub items: Vec<TopItem>,
    /// Where each item's own text lies, parallel to `items`: from its first word, a documentation block's `---` included, to the end of its last, the whitespace and plain comments after it left out — so nothing written between two items is either's. Empty for a module built rather than parsed. Like `Term`'s span, excluded from equality.
    pub spans: Vec<Span>,
}

impl PartialEq for Module {
    fn eq(&self, other: &Self) -> bool {
        self.items == other.items
    }
}

impl Module {
    /// A module of `items` built rather than parsed, which lie nowhere.
    pub fn built(items: Vec<TopItem>) -> Self {
        Self {
            items,
            spans: Vec::new(),
        }
    }

    /// This module with each item's span cut back to its own text, in it and in every module written inline within it: an item's parse runs on past its last word, over the whitespace and the plain `comments` up to where the next item begins.
    fn trimmed(mut self, comments: &[Span]) -> Self {
        for span in &mut self.spans {
            *span = own_text(span, comments);
        }
        for item in &mut self.items {
            if let TopItem::Mod(TopMod {
                module: Some(module),
                ..
            }) = item
            {
                *module = recurse(|| {
                    std::mem::replace(module, Module::built(Vec::new())).trimmed(comments)
                });
            }
        }

        self
    }
}

/// `span` without the whitespace and the plain comments that end it. `comments` are the parse's, ascending.
fn own_text(span: &Span, comments: &[Span]) -> Span {
    let text = &span.source.text();
    let mut end = span.end;
    loop {
        end = span.start + text[span.start..end].trim_end().len();
        // The last comment that begins before `end`: the one ending there, where the text ends in a comment.
        let before = comments.partition_point(|comment| comment.start < end);
        match before.checked_sub(1).map(|index| &comments[index]) {
            Some(comment) if comment.end == end && span.start <= comment.start => {
                end = comment.start;
            }
            _ => return Span::new(span.source.clone(), span.start, end),
        }
    }
}

impl Module {
    /// The compilation's reading of a module: an item the parser could not read, or text that begins none, is kept as [`TopItem::Broken`] and parsing resumes at the next item, so one mistake costs one item's diagnosis rather than the file's, and what is refused is a file whose head cannot be read. `str::parse` is the other reading — whole or nothing, refusing at the first broken item with that item's own error — for a fixture, a header a package reads to learn what it declares, and the formatter, none of which may act on a file it could not read whole.
    pub fn parse(source: &Arc<Source>) -> Result<Self, ParserError> {
        Self::parse_reading(source, false)
    }

    /// The module `source` holds, each item cut back to its own text by the comments its parse kept ([`Module::trimmed`]): recovering past a broken item, or refused at the first where `strict`.
    fn parse_reading(source: &Arc<Source>, strict: bool) -> Result<Self, ParserError> {
        profile!(PARSE, group = "module");
        let Ran { value, kept } = run_parser(source, |state| {
            parse_file_head
                .and_keep(parse_module_items(strict))
                .map(into_module)
                .parse(state)
        })?;

        Ok(value.trimmed(&kept))
    }

    /// The report of each item of it the parser could not read, an inline module's among them, in the order the items stand.
    pub fn unread(&self) -> Vec<Report> {
        let mut errors = Vec::new();
        for item in &self.items {
            broken_within(item, &mut errors);
        }

        told_once(errors.iter())
    }

    /// What `curios-module`'s `read_module` reads, with `text` standing in for what `path` holds — an editor's unsaved buffer.
    pub fn overlaid(path: &Path, text: &str) -> Result<Self, ParserError> {
        Self::parse(&Source::held(path, text))
    }
}

impl FromStr for Module {
    type Err = ParserError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        Module::parse_reading(&Source::inline(input), true)
    }
}

/// A whole program as written: a module of top-level items followed by one tail expression — the value the program computes. Parsed via `FromStr` (inline source) or read from a file by `curios-module`'s `read_entrypoint`. It carries no type: the grammar has no position for one, and what an entry is judged at is whoever compiles it's to state.
#[derive(Debug, Clone, PartialEq)]
pub struct Entrypoint {
    pub module: Module,
    pub tail: Term,
}

impl Entrypoint {
    pub(crate) fn new(module: Module, tail: Term) -> Self {
        Self { module, tail }
    }
}

/// What refuses a program whose declarations close its text, with no term after them: the rule, as the refusals of what stands past a program's final term state theirs, and where declarations alone belong.
const PROGRAM_ENDS_BEFORE_ITS_TERM: &[&str] = &[
    "a program closes with one term, the description it performs, and this text ends before one",
    "declarations alone are a module, which a `mod` line or a package's `lib.crs` declares",
];

/// The term `items` close with, and the end of the program past it: a program's whole tail.
fn closing<'a>(items: Vec<Recovered<TopItem>>) -> impl Parser<'a, Entrypoint> {
    parse_body
        .and_drop(parse_program_end::<Program>)
        .map(move |tail| Entrypoint::new(into_module(items), tail))
}

/// [`closing`] of items every one of which was read: where they end the text, the program is refused as one with no term. The end is asked for before a term is and never wanted: what stands there in a term's place is told as that.
fn closing_whole<'a>(items: Vec<Recovered<TopItem>>) -> impl Parser<'a, Entrypoint> {
    take_eof()
        .map(|()| true)
        .or(pure(false))
        .flat_map(|ended| match ended {
            true => fail(PROGRAM_ENDS_BEFORE_ITS_TERM).boxed(),
            false => closing(items).boxed(),
        })
}

/// Why a program's text was not read as one: each failure that kept it from being one, in the order they stand, of which there is at least one. The reading's own refusal stands alone. Where items were broken and nothing after them reads as the program's final term, the failures are those items' errors, every one, and then the term's own where text was left for one: a broken item's skipped text may hold the term, so where none was left its absence is theirs and no failure of its own. An item that may have been the final term's own ([`ParserError::is_contested`]) keeps the text from being a program whatever follows it: that may be the same term's statements, which read as definitions, and judged as such a right one is refused.
#[derive(Debug, Clone)]
pub struct Unread {
    first: ParserError,
    rest: Vec<ParserError>,
}

impl Unread {
    /// The first failure: what a reader that reports one thing reports.
    pub fn first(&self) -> &ParserError {
        &self.first
    }

    /// Each failure as its report, in the order they stand.
    pub fn reports(&self) -> Vec<Report> {
        told_once(iter::once(&self.first).chain(&self.rest))
    }
}

impl From<ParserError> for Unread {
    fn from(refusal: ParserError) -> Self {
        Self {
            first: refusal,
            rest: Vec::new(),
        }
    }
}

/// What the recovering reading of a program's text comes to: the program, or the failures that kept it from being one.
enum Closed {
    Program(Entrypoint),
    Unread(Unread),
}

/// [`closing`] of items some of which broke, with those items' errors, `first` and the `rest`: no term after them fails the program with each of those, and then with the term's own failure where text was left for one; and one of them that may have been the term's own fails it with each of those whatever follows ([`Unread`]).
fn closing_broken<'a>(
    items: Vec<Recovered<TopItem>>,
    first: ParserError,
    mut rest: Vec<ParserError>,
) -> impl Parser<'a, Closed> {
    let contested = first.is_contested() || rest.iter().any(ParserError::is_contested);

    move |state: ParserState<'a>| match closing(items).parse(state) {
        Ok((_, state)) if contested => Ok((Closed::Unread(Unread { first, rest }), state)),
        Ok((program, state)) => Ok((Closed::Program(program), state)),
        Err(error) => {
            if take_eof().parse(state).is_err() {
                rest.push(error);
            }

            Ok((Closed::Unread(Unread { first, rest }), state))
        }
    }
}

/// The group of [`PARSE`] a reading of a program's text opens.
pub const ENTRYPOINT: &str = "entrypoint";

impl Entrypoint {
    /// The compilation's reading of a program, recovering past a broken item as [`Module::parse`] does. A broken item that stands last swallows the tail, since a tail begins with no word an item does; the tail's absence is then the broken items' fault, and the reading fails with each one's error ([`Unread`]) rather than with a term missing at the end of the input. A tail that stands and does not read is told after them.
    pub fn parse(source: &Arc<Source>) -> Result<Self, Unread> {
        profile!(PARSE, group = ENTRYPOINT);
        let Ran { value, kept } = run_parser(source, |state| {
            parse_file_head
                .and_keep(parse_items(false))
                .flat_map(|items| {
                    let mut errors = broken(&items).into_iter();
                    match errors.next() {
                        Some(first) => closing_broken(items, first, errors.collect()).boxed(),
                        None => closing_whole(items).map(Closed::Program).boxed(),
                    }
                })
                .parse(state)
        })?;

        match value {
            Closed::Program(entrypoint) => Ok(entrypoint.trimmed(&kept)),
            Closed::Unread(unread) => Err(unread),
        }
    }

    /// A program read whole or not at all, `str::parse`'s reading: refused at the first broken item with that item's own error.
    fn parse_whole(source: &Arc<Source>) -> Result<Self, ParserError> {
        profile!(PARSE, group = ENTRYPOINT);
        let Ran { value, kept } = run_parser(source, |state| {
            parse_file_head
                .and_keep(parse_items(true))
                .flat_map(closing_whole)
                .parse(state)
        })?;

        Ok(value.trimmed(&kept))
    }

    /// This program with each item's span cut back to its own text by the `comments` its parse kept ([`Module::trimmed`]).
    fn trimmed(self, comments: &[Span]) -> Self {
        Entrypoint {
            module: self.module.trimmed(comments),
            tail: self.tail,
        }
    }
}

/// The formatter's parse product, one grammar for both file kinds: top-level items followed by an *optional* tail expression — a program has one, a prelude-style module file does not. The item/tail interlock is the entrypoint grammar's own: a top-level `let` requires its annotation, so an unannotated binding falls through to the tail as a local `let` term.
pub struct FormatInput {
    pub module: Module,
    /// Each item's span, parallel to `module.items` — the items themselves carry none.
    pub item_spans: Vec<Span>,
    /// The tail expression when the file is a program; its own term span carries its position.
    pub tail: Option<Term>,
    /// Every comment the parse consumed, ascending.
    pub comments: Vec<Span>,
}

pub fn parse_for_format(source: &Arc<Source>) -> Result<FormatInput, ParserError> {
    profile!(PARSE, group = "format");
    let Ran { value, kept } = run_parser(source, |state| {
        parse_file_head
            .and_keep(parse_items(true))
            .and(parse_optional_term)
            .and_drop(parse_program_end::<Program>)
            .parse(state)
    })?;
    let (items, tail) = value;
    let Module { items, spans } = into_module(items);

    Ok(FormatInput {
        module: Module::built(items),
        item_spans: spans,
        tail,
        comments: kept,
    })
}

/// The two kinds of file a text can be written as: a **program**, whose items a final term follows, and a **module**, which is items alone.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Form {
    Program,
    Module,
}

impl Form {
    /// The form `source`, written in `written`, takes. A Curios text is read as its compilation reads it, past each broken item ([`Module::parse`]): it is a module where its items end the text and no broken one reaches that end, an inline module's included, and a program otherwise — where a term follows them, where what follows is none, which a program's own reading says, and where the text ends in a broken item, whose skipped text may hold the final term, or holds one that may have been that term's own ([`Unread`]). Curios/Core has no reading that recovers, so a text of it is read whole or not at all: declarations alone are a module, and anything else is a program, a text that does not parse included.
    pub fn of(source: &Arc<Source>, written: WrittenIn) -> Self {
        let module = match written {
            WrittenIn::Program => run_parser(source, |state| {
                parse_file_head
                    .and_keep(parse_items(false))
                    .and_drop(take_eof())
                    .parse(state)
            })
            .is_ok_and(|ran| {
                !broken(&ran.value).iter().any(ParserError::is_contested)
                    && !ends_broken(&into_module(ran.value))
            }),
            WrittenIn::CoreText => CoreFile::parse(source).is_ok_and(|file| file.entry.is_none()),
        };

        match module {
            true => Self::Module,
            false => Self::Program,
        }
    }
}

impl Entrypoint {
    /// The trivial program `Io/pure(())`, built rather than parsed.
    ///
    /// What a unit with no written entry is compiled through. A library has none, so one is supplied for it, and every policy that does so replaces it with a synthesized tail before anything checks it. It is a program rather than the shortest text an entrypoint parses: `()` has type `{}` and nothing lifts a pure value into `Io`, so such a placeholder would be refused the moment a policy stopped replacing it.
    ///
    /// This is a program. It needs no text, so there is nothing to parse and nothing to fail; and it is the `IoPure` intrinsic rather than a path, so there is no name to resolve and no dependence on `/std` being reachable from a placeholder.
    pub fn trivial() -> Self {
        Self {
            module: Module::built(Vec::new()),
            tail: Term::from(Subterm::Intrinsic(Intrinsic::IoPure {
                result: Term::from(Subterm::TupleType(TupleType { fields: Vec::new() })),
                value: Term::from(Subterm::Tuple(Tuple { fields: Vec::new() })),
            })),
        }
    }
}

impl FromStr for Entrypoint {
    type Err = ParserError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        Entrypoint::parse_whole(&Source::inline(input))
    }
}

#[cfg(test)]
mod tests;
