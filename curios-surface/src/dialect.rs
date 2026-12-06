//! Which language a tree holds: a program, or Curios/Core, which writes what a program leaves to the elaborator.
//!
//! **One tree and one grammar, marked by the dialect.** Every node a program writes is a node Curios/Core writes too, so the tree and the parser are written once, generic over a [`Dialect`], and a dialect states each form only one of them writes as a type: Curios/Core's a node it reads, a program's one no value inhabits. So a program's tree holds no decorator and no declared path, and its grammar has no production for one: what Curios/Core writes and a program does not is refused in a program as the token the grammar did not expect.
//!
//! **What Curios/Core writes beyond a program.** An operand under a decorator, `#{field = value, …} operand`, a witness named by its identity and an intrinsic node by its variant ([`CoreForm`]); a declaration's head, the decorator before it and the absolute name it declares ([`CoreHead`]); the decorator before a case, and before a binder's word ([`Binder`](crate::Binder)); a `use` binder's word, where a program's witness binder has none; and the file a `.crsc` is ([`CoreFile`]), whose items are joined into groups by `and` whatever their kinds, and whose entry states its type.
//!
//! **What a print shows and no grammar reads back is a dialect too**, [`Shown`]: Curios/Core's forms over its own terms, and the forms only a bounded print or a reader's spelling writes ([`ShownForm`]). A dump, a certifier's refusal and a report's term are shown, since each may elide; a tree no parser makes a shown one, so none is ever read as Curios/Core.
//!
//! **One writer builds either tree** ([`Rendered`]): Curios/Core written whole, the text a reader reads back, is Curios/Core's own tree, and everything else a shown one. What only a shown tree holds is built under a leave Curios/Core's tree has no value of, so a whole print holding `…` or a reader's token is no tree the writer can build, and the print is the reader's inverse by its type.
//!
//! **What a text is written in is its name's** ([`WrittenIn`]): a file whose name ends in `.crsc` is Curios/Core and any other a program, the one rule every reader of a file asks, and a text with no file states its own. A guess from the text would choose the grammar it is read by, and a closing term alone reads in both.

#[cfg(test)]
mod tests;

use {
    crate::{Label, StrLit, Term, TopConcept, TopForeign, TopInduct, TopLet, TopStruct, TopTest},
    curios_common::Span,
    curios_core::{Global, LevelHead, WitnessId},
    std::{fmt, path::Path},
};

/// What a text is written in, as a value: what a reader reads a text as, where [`Dialect`] is what a tree holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WrittenIn {
    /// A program or a module, a `.crs`.
    Program,
    /// Curios/Core, a `.crsc`.
    CoreText,
}

impl WrittenIn {
    /// Each dialect, in the order a file's extension is tried.
    pub const EVERY: [WrittenIn; 2] = [WrittenIn::Program, WrittenIn::CoreText];

    /// What the file at `path` is written in, by its name alone: Curios/Core where its extension is a `.crsc`'s, and a program otherwise, a file named with no extension among them.
    pub fn of(path: &Path) -> Self {
        path.extension()
            .and_then(|extension| extension.to_str())
            .and_then(Self::of_extension)
            .unwrap_or(Self::Program)
    }

    /// The dialect whose files take `extension`, written without its dot, where one does.
    pub fn of_extension(extension: &str) -> Option<Self> {
        Self::EVERY
            .into_iter()
            .find(|written| written.extension() == extension)
    }

    /// The extension a file written so takes, without its dot.
    pub fn extension(self) -> &'static str {
        match self {
            WrittenIn::Program => "crs",
            WrittenIn::CoreText => "crsc",
        }
    }
}

/// A language a tree is written in, by the forms it writes beyond the other's.
pub trait Dialect: Clone + fmt::Debug + PartialEq + 'static {
    /// What the dialect writes in an operand's place beyond the forms both write.
    type Form: Clone + fmt::Debug + PartialEq;
    /// What the dialect writes in a pattern's place beyond the patterns both write: a dispatch's key no numeral spells.
    type PatternForm: Clone + fmt::Debug + PartialEq;
    /// What a declaration's head writes beside its label.
    type Head: Clone + fmt::Debug + PartialEq;
    /// What a decorator states: before a case, a declaration's word, a group's `and`, or a binder's word. None where nothing is written.
    type Fields: Clone + fmt::Debug + PartialEq + Default;
    /// A form only a program writes, around what it holds: that in a program and in a shown tree, and no value in Curios/Core, which spells Core and nothing a program leaves to lowering.
    type Sugar<T: Clone + fmt::Debug + PartialEq>: Clone + fmt::Debug + PartialEq;
    /// What a program may leave out and Curios/Core writes: optional in a program and in a shown tree, and always there in Curios/Core.
    type Stated<T: Clone + fmt::Debug + PartialEq>: Clone + fmt::Debug + PartialEq;
    /// What a tree is built under to hold what Curios/Core does not write — a program's sugar, and in a shown tree what no grammar reads back: no value in Curios/Core, so no parse and no walk puts either in its tree.
    type Leave: Copy;

    /// Whether a `let` chain stands wherever a term does: in Curios/Core, which spells the blocks Core holds wherever they stand, and not in a program, which reads one only as a body, the parser's and the printer's rule alike.
    const CHAINS_ANYWHERE: bool;

    /// The leave this dialect grants, where it grants one.
    fn leave() -> Option<Self::Leave>;

    /// `form`, as this dialect holds a program's sugar.
    fn sugar<T: Clone + fmt::Debug + PartialEq>(leave: Self::Leave, form: T) -> Self::Sugar<T>;

    /// What `sugar` holds.
    fn sugared<T: Clone + fmt::Debug + PartialEq>(sugar: &Self::Sugar<T>) -> &T;

    /// What `sugar` holds, taken out of it.
    fn into_sugared<T: Clone + fmt::Debug + PartialEq>(sugar: Self::Sugar<T>) -> T;

    /// The leave `sugar` was built under, which a dialect that holds it grants.
    fn leave_of<T: Clone + fmt::Debug + PartialEq>(sugar: &Self::Sugar<T>) -> Self::Leave;

    /// `value`, stated.
    fn stated<T: Clone + fmt::Debug + PartialEq>(value: T) -> Self::Stated<T>;

    /// Nothing, where a program leaves the value out.
    fn omitted<T: Clone + fmt::Debug + PartialEq>(leave: Self::Leave) -> Self::Stated<T>;

    /// What `stated` states, where it states anything.
    fn statement<T: Clone + fmt::Debug + PartialEq>(stated: &Self::Stated<T>) -> Option<&T>;

    /// What `stated` states, taken out of it, where it states anything.
    fn into_statement<T: Clone + fmt::Debug + PartialEq>(stated: Self::Stated<T>) -> Option<T>;
}

/// The language a person writes: a `.crs` file, a program or a module.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Program;

/// Core written as text, with nothing left to an elaborator: a `.crsc` file, and what a dump and a certifier's refusal print.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CoreText;

/// A form a dialect cannot write: no value, so its tree holds none.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Unwritable {}

impl Dialect for Program {
    type Form = Unwritable;
    type PatternForm = Unwritable;
    type Head = ();
    type Fields = ();
    type Sugar<T: Clone + fmt::Debug + PartialEq> = T;
    type Stated<T: Clone + fmt::Debug + PartialEq> = Option<T>;
    type Leave = ();
    const CHAINS_ANYWHERE: bool = false;

    fn leave() -> Option<()> {
        Some(())
    }

    fn sugar<T: Clone + fmt::Debug + PartialEq>((): (), form: T) -> T {
        form
    }

    fn sugared<T: Clone + fmt::Debug + PartialEq>(sugar: &T) -> &T {
        sugar
    }

    fn into_sugared<T: Clone + fmt::Debug + PartialEq>(sugar: T) -> T {
        sugar
    }

    fn leave_of<T: Clone + fmt::Debug + PartialEq>(_: &T) {}

    fn stated<T: Clone + fmt::Debug + PartialEq>(value: T) -> Option<T> {
        Some(value)
    }

    fn omitted<T: Clone + fmt::Debug + PartialEq>((): ()) -> Option<T> {
        None
    }

    fn statement<T: Clone + fmt::Debug + PartialEq>(stated: &Option<T>) -> Option<&T> {
        stated.as_ref()
    }

    fn into_statement<T: Clone + fmt::Debug + PartialEq>(stated: Option<T>) -> Option<T> {
        stated
    }
}

impl Dialect for CoreText {
    type Form = CoreForm;
    type PatternForm = CoreIntrinsic;
    type Head = CoreHead;
    type Fields = Vec<DecoratorField>;
    type Sugar<T: Clone + fmt::Debug + PartialEq> = Unwritable;
    type Stated<T: Clone + fmt::Debug + PartialEq> = T;
    type Leave = Unwritable;
    const CHAINS_ANYWHERE: bool = true;

    fn leave() -> Option<Unwritable> {
        None
    }

    fn sugar<T: Clone + fmt::Debug + PartialEq>(leave: Unwritable, _: T) -> Unwritable {
        match leave {}
    }

    fn sugared<T: Clone + fmt::Debug + PartialEq>(sugar: &Unwritable) -> &T {
        match *sugar {}
    }

    fn into_sugared<T: Clone + fmt::Debug + PartialEq>(sugar: Unwritable) -> T {
        match sugar {}
    }

    fn leave_of<T: Clone + fmt::Debug + PartialEq>(sugar: &Unwritable) -> Unwritable {
        *sugar
    }

    fn stated<T: Clone + fmt::Debug + PartialEq>(value: T) -> T {
        value
    }

    fn omitted<T: Clone + fmt::Debug + PartialEq>(leave: Unwritable) -> T {
        match leave {}
    }

    fn statement<T: Clone + fmt::Debug + PartialEq>(stated: &T) -> Option<&T> {
        Some(stated)
    }

    fn into_statement<T: Clone + fmt::Debug + PartialEq>(stated: T) -> Option<T> {
        Some(stated)
    }
}

/// What a print shows and no grammar reads back: Curios/Core's forms, and the ones only a bounded print or a reader's spelling writes. No parser makes a tree of it, so none is read as Curios/Core.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Shown;

impl Dialect for Shown {
    type Form = ShownForm;
    type PatternForm = CoreIntrinsic<Shown>;
    type Head = CoreHead<Shown>;
    type Fields = Vec<DecoratorField<Shown>>;
    type Sugar<T: Clone + fmt::Debug + PartialEq> = T;
    type Stated<T: Clone + fmt::Debug + PartialEq> = Option<T>;
    type Leave = ();
    const CHAINS_ANYWHERE: bool = true;

    fn leave() -> Option<()> {
        Some(())
    }

    fn sugar<T: Clone + fmt::Debug + PartialEq>((): (), form: T) -> T {
        form
    }

    fn sugared<T: Clone + fmt::Debug + PartialEq>(sugar: &T) -> &T {
        sugar
    }

    fn into_sugared<T: Clone + fmt::Debug + PartialEq>(sugar: T) -> T {
        sugar
    }

    fn leave_of<T: Clone + fmt::Debug + PartialEq>(_: &T) {}

    fn stated<T: Clone + fmt::Debug + PartialEq>(value: T) -> Option<T> {
        Some(value)
    }

    fn omitted<T: Clone + fmt::Debug + PartialEq>((): ()) -> Option<T> {
        None
    }

    fn statement<T: Clone + fmt::Debug + PartialEq>(stated: &Option<T>) -> Option<&T> {
        stated.as_ref()
    }

    fn into_statement<T: Clone + fmt::Debug + PartialEq>(stated: Option<T>) -> Option<T> {
        stated
    }
}

/// A dialect a render of Core builds a tree of: Curios/Core's own, which a reader reads back, or a shown one. Both hold Curios/Core's forms; what no grammar reads is built only under the dialect's leave ([`Dialect::Leave`]), which a shown tree's render holds and Curios/Core's has no value of, so no walk writes one into a tree a reader reads.
pub trait Rendered:
    Dialect<
        Head = CoreHead<Self>,
        Fields = Vec<DecoratorField<Self>>,
        PatternForm = CoreIntrinsic<Self>,
    >
{
    /// A form of Curios/Core, as this dialect holds one.
    fn core(form: CoreForm<Self>) -> Self::Form;

    /// The form of Curios/Core `form` is, where it is one.
    fn form_core(form: &Self::Form) -> Option<&CoreForm<Self>>;

    /// `…`, what a bounded print leaves out.
    fn elided(leave: Self::Leave) -> Self::Form;

    /// A token as a reader's spelling writes it, which no grammar reads.
    fn spelled(leave: Self::Leave, text: String) -> Self::Form;

    /// A metavariable as a reader is shown it, with its spine after it.
    fn metavar(leave: Self::Leave, id: String, spine: Vec<Term<Self>>) -> Self::Form;

    /// A term elaboration ascribed a type, as a reader is shown it.
    fn ascribed(leave: Self::Leave, term: Term<Self>, type_: Term<Self>) -> Self::Form;
}

impl Rendered for CoreText {
    fn core(form: CoreForm) -> CoreForm {
        form
    }

    fn form_core(form: &CoreForm) -> Option<&CoreForm> {
        Some(form)
    }

    fn elided(leave: Unwritable) -> CoreForm {
        match leave {}
    }

    fn spelled(leave: Unwritable, _: String) -> CoreForm {
        match leave {}
    }

    fn metavar(leave: Unwritable, _: String, _: Vec<Term<CoreText>>) -> CoreForm {
        match leave {}
    }

    fn ascribed(leave: Unwritable, _: Term<CoreText>, _: Term<CoreText>) -> CoreForm {
        match leave {}
    }
}

impl Rendered for Shown {
    fn core(form: CoreForm<Shown>) -> ShownForm {
        ShownForm::Core(form)
    }

    fn form_core(form: &ShownForm) -> Option<&CoreForm<Shown>> {
        match form {
            ShownForm::Core(form) => Some(form),
            _ => None,
        }
    }

    fn elided((): ()) -> ShownForm {
        ShownForm::Elided
    }

    fn spelled((): (), text: String) -> ShownForm {
        ShownForm::Spelled(text)
    }

    fn metavar((): (), id: String, spine: Vec<Term<Shown>>) -> ShownForm {
        ShownForm::Metavar { id, spine }
    }

    fn ascribed((): (), term: Term<Shown>, type_: Term<Shown>) -> ShownForm {
        ShownForm::Ascribed { term, type_ }
    }
}

/// What a shown term writes in an operand's place beyond a program's forms.
#[derive(Debug, Clone, PartialEq)]
pub enum ShownForm {
    /// A form of Curios/Core.
    Core(CoreForm<Shown>),
    /// `…`: what a bounded print leaves out, no token of the language.
    Elided,
    /// A token as the shown spelling writes it, which no grammar reads: a name with its instance, `F.{u}/c`, a sort at a level, `Type.{u+1}`, a string past the length a report quotes.
    Spelled(String),
    /// A metavariable as a reader is shown it, `?7`, with its spine after it, `?7[x, y]`, where an entry is other than a variable.
    Metavar { id: String, spine: Vec<Term<Shown>> },
    /// A term elaboration ascribed a type, as a reader is shown it, `(e: T)`: no surface form states a type beside a bare term.
    Ascribed {
        term: Term<Shown>,
        type_: Term<Shown>,
    },
}

/// What Curios/Core writes in an operand's place and a program cannot.
#[derive(Debug, Clone, PartialEq)]
pub enum CoreForm<D: Dialect = CoreText> {
    /// A decorator and the operand it attaches to.
    Decorated(Decorated<D>),
    /// A witness named by its identity, `/std/Nat/witness~/std/ops/Add(Nat)`: a program reaches one by resolution alone.
    Witness(WitnessId),
    /// An intrinsic node, `#NatAdd(a, b)`: `#` and its Core variant's name, then its operands where it has any, each a value as a decorator writes one.
    Intrinsic(CoreIntrinsic<D>),
}

/// An intrinsic node as Curios/Core writes it: what its operands mean is its variant's to say.
#[derive(Debug, Clone, PartialEq)]
pub struct CoreIntrinsic<D: Dialect = CoreText> {
    pub variant: Label,
    pub operands: Option<Vec<CoreValue<D>>>,
}

/// `#{field = value, …} operand`: what a Core node holds beside what its surface spelling says — a level, a definition's proof mark, a match's stated type, a node other than the one the spelling suggests. It attaches to an applied primary, so `#{…} f(x)` states fields of the call and `(#{…} f)(x)` of its head, and a larger term is parenthesized.
#[derive(Debug, Clone, PartialEq)]
pub struct Decorated<D: Dialect = CoreText> {
    pub fields: Vec<DecoratorField<D>>,
    pub operand: Operand<D>,
}

/// What a decorator attaches to: a term, or a node its fields state whole, which stands nowhere but under a decorator.
#[derive(Debug, Clone, PartialEq)]
pub enum Operand<D: Dialect = CoreText> {
    Term(Term<D>),
    /// `_`: a variable no binder in the text binds, by its index, or a node a `share` before it named.
    Placeholder,
    /// `?`: a metavariable, by its id, its origin and its spine.
    Metavar,
}

/// One field a decorator states: the name of the Core field, and its value.
#[derive(Debug, Clone, PartialEq)]
pub struct DecoratorField<D: Dialect = CoreText> {
    pub label: Label,
    pub value: CoreValue<D>,
}

/// What a decorator's field holds, and an intrinsic's operand.
#[derive(Debug, Clone, PartialEq)]
pub enum CoreValue<D: Dialect = CoreText> {
    /// A term: a name, a call, a level, a literal, a whole term a field states.
    Term(Term<D>),
    /// `{field = value, …}`: a struct-valued field, each field it omits at the template's.
    Fields(Vec<DecoratorField<D>>),
    /// `[value, …]`: a list.
    List(Vec<CoreValue<D>>),
    /// `/`, the root module.
    Root,
    /// `"…"`: a text, as Core holds a binder's or a field's name, or a host's function.
    Text(StrLit),
    /// `Implicit { callee = …, position = 0 }`: a variant of Core's that holds fields, each by its label, one Core holds as optional absent where it holds none.
    Variant {
        name: Label,
        fields: Vec<DecoratorField<D>>,
    },
    /// A level, `u + 1` or `max(u, v + 1)`: one part, or the `max` of several. Core holds a level apart from its terms, so a field that holds levels — `level`, `levels` — reads one by a grammar of its own.
    Level(Vec<LevelPart>),
    /// A constraint between two levels, `u + 1 <= v`, which a field that holds constraints — `constraints` — reads by the levels' grammar.
    Constraint {
        lower: Vec<LevelPart>,
        upper: Vec<LevelPart>,
    },
}

/// One part of a level: a parameter by its letter or an unsolved level, `#{id = 4} ?`, under its offset, `u + 1`; with no head, a constant, the offset alone. Where it is written is no part of it, as a term's span is not.
#[derive(Debug, Clone)]
pub struct LevelPart {
    pub head: Option<LevelHead>,
    pub offset: u32,
    pub span: Option<Span>,
}

impl PartialEq for LevelPart {
    fn eq(&self, other: &Self) -> bool {
        (self.head, self.offset) == (other.head, other.offset)
    }
}

/// What Curios/Core writes in a declaration's head: the decorator before it, and the name it declares, which is absolute.
#[derive(Debug, Clone, PartialEq)]
pub struct CoreHead<D: Dialect = CoreText> {
    /// What the decorator before the declaration states of it: before its declaring word for a group's first member, before `and` for a later one.
    pub fields: Vec<DecoratorField<D>>,
    /// The name declared, by its path or a witness's identity; the member's label is the path's last segment, or the identity as written.
    pub name: Global,
}

/// What a `.crsc` file holds: a module's items, then the entry a program closes with where it is one.
#[derive(Debug, Clone, PartialEq)]
pub struct CoreFile<D: Dialect = CoreText> {
    pub items: Vec<CoreItem<D>>,
    pub entry: Option<CoreEntry<D>>,
}

/// The term a program closes with, and the type it states on the line beneath it.
#[derive(Debug, Clone, PartialEq)]
pub struct CoreEntry<D: Dialect = CoreText> {
    pub body: Term<D>,
    pub type_: Option<Term<D>>,
}

/// One item of Curios/Core. A group holds definitions or nominal declarations of one kind, so a group of two kinds is no item.
#[derive(Debug, Clone, PartialEq)]
pub enum CoreItem<D: Dialect = CoreText> {
    /// One definition, or a group of them joined by `and`.
    Lets(Vec<TopLet<D>>),
    /// One nominal declaration, or a group of them joined by `and`.
    Nominals(CoreNominals<D>),
    Foreign(TopForeign<D>),
    Test(TopTest<D>),
}

/// The forms of a nominal declaration, in the order they are written: families, records or concepts, never two kinds at once.
#[derive(Debug, Clone, PartialEq)]
pub enum CoreNominals<D: Dialect = CoreText> {
    Induct(Vec<TopInduct<D>>),
    Struct(Vec<TopStruct<D>>),
    Concept(Vec<TopConcept<D>>),
}
