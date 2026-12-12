//! How Core is spelled: the naming policy a term is written by ([`Spelling`]), which the writer of Curios/Core (`core_text`) builds every term's tree through — as Curios/Core proper for a dump and a certifier's refusal, and in its reader's spelling for every term a reader is shown, a term the translation to the surface tree declines among them. A report's term is translated back to the surface tree ([`from_core()`]) and printed as source is, through the same policy.

use {
    crate::{
        CoreEntry, CoreFile, CoreHead, CoreItem, CoreNominals, CoreText, CoreValue, Decoration,
        DecoratorField, FlatMatch, Frame, LetSignature, Lowered, Node, Printable, Rendered, Shown,
        ShownOptions, Spellings, TopForeign, TopLet, TopTest, WordAt, bracketed, core_written,
        decoration_fields, family_declared, from_core, level_spelled, nested, print_core_entry,
        print_core_item, print_core_term, print_shown, print_shown_entry, print_shown_item,
        print_term, reader_level, record_declared, spellings_reaching, text_value, tree,
        universe_context_written, value, word_value,
    },
    curios_abi::{ForeignFunction, StdioCodes},
    curios_common::{InfixOp, MAX_LINE_WIDTH, Plicity, Qualifier, Symbol, SyntaxRegistry},
    curios_core::{
        Arity, Atom, Bound, Build, Cursor, Definition, DefinitionKind, Definitions, Entry, Free,
        Func, Global, HeadKey, InductArm, Instance, Intrinsic, Item, Label, Level, Lexicon, Marks,
        Members, Mention, Nat, Nominal, Notation, Program, Scope, Shaped, Sharing, StructDecl,
        Subterm, Symbols, Term, UniverseContext, UniverseError, WitnessKey, inconsistent_sort,
        suffixes_of,
    },
    curios_num::{Binary, Floating, Integer, Natural, Rounding},
    curios_print::{Printer, run_printer, run_printer_within},
    std::{
        cell::{Cell, RefCell},
        collections::{BTreeMap, BTreeSet, HashMap},
        fmt, iter,
        rc::Rc,
        sync::{Arc, OnceLock},
    },
};

// === Source-style names (diagnostics) ========================================
//
// Core spells names for the certifier's convenience, not the reader's: every binder is opened under a `Context::fresh` gensym (`n#15`, `(n#0 : Nat) -> …`) and every global is its fully-qualified canonical path (`/std/Vec/Vec`, `/sys/Nat/Nat`). A [`Spelling`] rewrites both back toward what the user wrote; the one a registry makes ([`Spelling::new`]) changes nothing, so a faithful render ([`Faithful::faithful`]) leaves names untouched.
//
// The configuration is threaded, not ambient. `Display::fmt` has no parameter channel, and thread-locals installed around a render would make a term's spelling depend on an enclosing frame nobody could see from the call, and "should this consumer erase universes?" a question answered by accident of where the installer sat rather than by the consumer. [`Spelled`] restores the parameter: `term.spelled(&spelling)` is an ordinary value that implements `Display`, and every printer function threads a `Frame` carrying that spelling beside the binder depth.
//
// axis (a) — local binders: a *rename map* (built by `build_rename` over `display_names`) alpha-renames the whole fragment — free vars *and* binder labels. A source hint is used bare when unique; distinct names sharing a hint, or shadowing a global's displayed rendering — whatever axis (b) spells it as — take minimal `hint2`, `hint3`, … suffixes, so no two binders ever read alike. A hintless (compiler-minted) binder spells `_` — or is elided — at its label site when nothing references it, and borrows the fallback hint `x` when something does: `_` in a reference position would read as a hole and could not co-spell with its binder. A hintless binder that stands free in the shown term, a payload its pattern left out, has no label site there and spells `?⁰`, `?¹`, …, since an identifier may hold a digit of any form and `?` is no identifier character.
//
// axis (b) — globals. A report spells each one as name resolution would find it from where its reader stands ([`ReaderNames`]): the shortest of a declaration of the reader's module by its label, a path into one of its child modules, an import in scope at the reader's definition as it was written, and an absolute path whose audience includes the reader — the text stage's [`Spellings`], since only it sees re-exports and visibility — each past one whose head a local in scope there is written as, which resolution meets first ([`ReaderPosition`]). Where none reaches it this printer writes it in full, and the reader's printer declines the term ([`Spelling::reached`]). A suffix unique among the unit's symbols is not the same thing: `Ord` is such a suffix and resolves nowhere `/std/ops/Ord` was not imported. A dump writes every global by its absolute path, as Curios/Core proper does. Renders without a reader — the certifier's refusals, and a report a caller could hand no spellings — take a *shorten map* instead ([`Shorten`], over the symbols of the unit a reader wrote and then of the units around it, [`Spelling::with_lexicons`]), each qualified path's shortest unambiguous `/`-suffix, the reader's unit first, so its declarations settle their own spelling before what surrounds them competes for it. Why reports spell for a reader is `documentation/design/tooling/a-diagnostic-spells-what-its-reader-can-write.md`.
//
// axis (c) — universe instances: a flag suppressing the `.{…}` an instantiated nominal head carries. Curios has no spelling for an instance — solved (`Option.{0}`) or unsolved (`Eq.{?u271}`) alike — so a diagnostic that shows one asks the reader to decode elaboration state. Goal reports and errors alike carry raw terms all the way to the formatter, so both suppress at the printer. Diagnostics set it; `wonder --stage`'s dumps deliberately do not, because a dump is read *about* the compiler and its levels are the point.
//
// A `Type`'s own level is suppressed only when it is *metavariable-headed*. The level is that node's whole content, so erasing a concrete one could render two distinct sorts identically — but an unsolved level names nothing a reader can act on, and it is the common case: a diagnostic over a polymorphic head reports `(A: Type.{?u263}) -> Nat` against `((Type.{?u261}) -> Type.{?u262}) -> Nat`, three placeholders competing with the disagreement they surround. Suppressing every level was rejected for the case that cannot be ruled out — two distinct concrete levels rendering as `Type` against `Type` — and a whole-fragment "show it only when it disambiguates" pass was rejected as context-dependent rendering: unlike a binder name, which is inherently relative, a level is an absolute fact about the term.
//
// axis (e) — unsolved metavariables: a flag spelling every metavariable as a bare `?`. An id such as `?2677` is elaboration state — a counter a reader cannot decode and the surface cannot write — and a diagnostic carrying one reads as three placeholders competing with the disagreement they surround: the transcript case is `inferred: Prop, expected: Eq(@?2677)(?2679, ?2680)`, where `Eq(@?)(?, ?)` says what the reader needs, that *some* equality was expected. Two distinct metavariables rendering alike is not the hazard it is for levels: a mismatch is reported between rigid structure, and two unsolved metavariables facing each other unify rather than mismatch, so no diagnostic hinges on telling them apart. Diagnostics set it; `wonder --stage`'s dumps do not, for axis (c)'s reason.
//
// axis (f) — string literals: the identity of the certified `Str` declaration, so a literal spells as the text it stands for rather than as the struct over its bytes. A `Str` is bytes beside the proof certifying them, and a report that spells one structurally — `Str { 0x[0x62, 0x6F, 0x64, 0x79], True/qed() }` for `"body"` — buries the one thing the reader wrote under the representation that certifies it. The identity is supplied rather than spelled: this crate sits below `curios-module`, which holds the prelude, so it may not name a prelude declaration and takes the one the syntax registry names instead. Diagnostics and goal reports set it; `wonder --stage`'s dumps do not, for axis (c)'s reason.
//
// axis (h) — witnesses: the witness binders in scope where a reader stands ([`ReaderPosition`]), so that a reader's printer declines a term that refers to one, the grammar writing no name beside the witness mark. Which witnesses a report's term leaves out is settled before the term reaches a printer: the elaborator writes it as a program writes it where the reader stands, a witness resolution puts back there an open slot (`curios-elab`'s `written`). This printer prints a witness as it stands, which is what a dump, a certifier's refusal and a term a reader's printer declines are read as. Reports set it. Why is `documentation/design/tooling/a-diagnostic-spells-what-its-reader-can-write.md`.
//
// axis (i) — proofs: a flag under which the proof an intrinsic holds of its bound is written, a call taking it after its operands under `@` and an operator giving way to its function's call, wherever the proof is no place left to elaboration (`states`). A report sets it: its terms reach a printer through the elaborator's walk (`curios-elab`'s `written`), which leaves a proof elaboration proves again where the reader stands as a held place, so what is written is what the reader must write and `n / d` stays `n / d` where its bound is a fact in scope. A render the walk never saw — an answer's type, a dump — leaves it off, and writes no proof, as a program whose bounds discharge writes none.
//
// `Spelling::label` consults the shorten map first (globals), then the rename map (locals); a name in neither renders verbatim.

/// How a term is spelled for a reader. The one a registry makes ([`Spelling::new`]) spells nothing differently, which is what a faithful render uses.
#[derive(Clone)]
pub struct Spelling {
    /// The root every intrinsic is written under, read off the registry the spelling is made with ([`RootSyntax::sys`](curios_common::RootSyntax)).
    sys: &'static str,
    /// axis (a) — local binders to their source-style names.
    pretty: Option<Rc<Rename>>,
    /// axis (b) without a reader — global qualified names to their shortest unambiguous suffix.
    shorten: Option<Rc<Shorten>>,
    /// axis (c) — whether to suppress universe instances and metavariable-headed levels.
    erase_universes: bool,
    /// axis (d) — each unit's nominal declarations' parameter plicities, the reader's own unit first, so an applied family is marked the way a use site would write it. A name resolves to one declaration, so the first unit to list it answers.
    nominal_plicities: Vec<Rc<Marks>>,
    /// axis (e) — whether every metavariable spells as a bare `?`.
    anonymous_metavars: bool,
    /// axis (f) — the certified-string declaration, so a `Str` literal spells as its own text.
    string_literal: Option<Global>,
    /// axis (i) — whether the proof an intrinsic holds is written where it is no place left to elaboration.
    stated_proofs: bool,
    /// axis (b) for a reader: how the unit's names can be written and where its definitions sit, so a global is spelled as resolution would find it from where the reader stands. Takes precedence over the shorten map, which stays what a render without a reader — a dump, a certifier refusal — spells by.
    names: Option<Rc<ReaderNames>>,
    /// Where the reader stands (axes (b) and (h)).
    reader: ReaderPosition,
    /// Each unit's structure fields and constructor payloads, the reader's own unit first: the marks and labels a field, a literal's entry and a constructor's argument are written by.
    members: Vec<Rc<Members>>,
    /// Whether a term shown to a reader is translated back to the surface tree and printed as a program writes it ([`from_core()`]), and printed here only where the translation declines.
    translated: bool,
    /// Whether the reader's printer declined a term this spelling rendered. Shared by a spelling's copies and begun anew where a reader is placed ([`Spelling::for_reader`]), so it is one report's to read.
    declined: Rc<Cell<bool>>,
    /// Whether a term is written in Curios/Core proper, every field it holds stated, or in its reader's spelling: what a dump and a certifier's refusal are read as, and what reads back as the term ([`Spelling::core_text`]).
    core_text: bool,
    /// Whether a term is written whole, however far its tree outgrows its graph: Curios/Core a reader reads back, where a dump and a report are bounded and elide what is past their bound ([`Minting::elides`]).
    whole: bool,
    /// Whether Curios/Core is written as a text of its own — a file, a dump — rather than as a term inside a sentence: a decorated term on its line where it fits there whole, and otherwise its decorator on a line of its own above it, at the workspace's line width ([`Spelling::written_as_text`]).
    as_text: bool,
    /// Whether a whole write names each node it meets again rather than writing it again ([`Spelling::with_sharing`]).
    shares: bool,
    /// The nodes the dry run of a render under [`Spelling::with_sharing`] met more than once, by where the render meets each: what the render names, set where the dry run that found them hands its words over ([`Spelling::with_words`]).
    shared: Option<Rc<SharedNodes>>,
    /// The members of the group item being written, by the local each one's scopes are opened at: a member is written by its path where its group names it, and an instance of a member, a global its group does not bind, under `#{node = Instance}` ([`Spelling::grouping`]).
    group: Option<Rc<HashMap<Free, Instance>>>,
    /// The key the next node met again is named by. Shared by a spelling's copies, so the terms of one print take keys of their own, and begun anew where a print begins ([`Spelling::begun`]), so a print names its nodes alike each time.
    keys: Rc<Cell<u64>>,
    /// What a test's and a foreign row's forms are made against, where a module's printer is handed it ([`FormScope`]).
    form_scope: Option<Rc<FormScope>>,
    /// The items of a module written, by a name each declares, where a write is of a declaration's part: the module stays what each is written in ([`Spelling::narrowed_to`]).
    only: Option<Rc<BTreeSet<Global>>>,
}

/// What a form that implies a definition is made against beside its own text: the syntax registry its terms name the compiler's declarations through, and the entries of the units it is read over, by their formers' names. A printer handed one writes a test and a foreign row in their forms, `test /t => …;` and `foreign /f(Bytes) -> Bytes;`, and a reader of Curios/Core is handed the same to make their definitions from ([`Definition::test`], [`Definition::foreign`]).
pub struct FormScope {
    pub syntax: SyntaxRegistry,
    pub entries: HashMap<Global, Rc<Nominal>>,
    /// The foreign rows of the units it is read over, by the declarations that state them: what a call across the wire in the text is made through.
    pub rows: HashMap<Global, Arc<ForeignFunction>>,
}

impl FormScope {
    /// The scope of a text read over `units` under `syntax`: every entry their items hold.
    pub fn over<'d>(
        syntax: SyntaxRegistry,
        units: impl IntoIterator<Item = &'d Definitions>,
    ) -> Self {
        let mut entries = HashMap::new();
        let mut rows = HashMap::new();
        for item in units
            .into_iter()
            .flat_map(|definitions| definitions.items.iter())
        {
            if let Item::Let(definition) = item
                && let Some(row) = foreign_row(definition)
            {
                rows.insert(definition.name, row);
            }
            if let Item::Nominal(nominals) = item {
                for (name, entry) in nominals.entries() {
                    entries.insert(*name, Rc::clone(entry));
                }
            }
        }

        Self {
            syntax,
            entries,
            rows,
        }
    }
}

/// Where a reader stands when they read a rendered term: the definition they wrote it in (the entrypoint's final term when `None`), whose module and imports decide what reaches a name, the witness binders in scope there, outermost first, which no program refers to by name, and the locals in scope there, whose written names a reader's spelling of a global reaches before it reaches the global.
#[derive(Clone, Debug, Default)]
pub struct ReaderPosition {
    pub owner: Option<Global>,
    pub witnesses: Rc<[Free]>,
    pub locals: Rc<[Free]>,
}

/// What axis (b) spells a global by for a reader: the unit's [`Spellings`] and the module each of its definitions sits in, asked of the definition a reader stands in, with the spellings already asked for.
pub struct ReaderNames {
    spellings: Rc<Spellings>,
    islands: Islands,
    memo: RefCell<Asked>,
}

/// The module the definition a global names is declared in, asked for by the global ([`Minted::island`](crate::Minted::island)): what a reader standing in it reaches a name from.
pub type Islands = Box<dyn Fn(&Global) -> Qualifier>;

/// The spellings a render already asked for, keyed by the definition the reader stands in and the global spelled, shortest first — none where the reader can reach it by none.
type Asked = HashMap<(Option<Global>, Global), Rc<[String]>>;

impl ReaderNames {
    pub fn new(spellings: Rc<Spellings>, islands: Islands) -> Self {
        Self {
            spellings,
            islands,
            memo: RefCell::default(),
        }
    }

    /// The shortest spelling of `global` the reader reaches it by: the first whose head no local in scope is written as, since resolution meets a binder before any declaration, so a spelling a local hides reaches the local where the reader writes it. An absolute path's head is no name, and stands past every local.
    fn spell(&self, reader: &ReaderPosition, global: &Global) -> Option<String> {
        let key = (reader.owner, *global);
        let asked = self.memo.borrow().get(&key).cloned();
        let spellings = match asked {
            Some(spellings) => spellings,
            None => {
                let island = reader
                    .owner
                    .as_ref()
                    .map(|owner| (self.islands)(owner))
                    .unwrap_or_else(Qualifier::empty);
                let spellings: Rc<[String]> =
                    spellings_reaching(&self.spellings, &island, reader.owner.as_ref(), global)
                        .into();
                self.memo.borrow_mut().insert(key, Rc::clone(&spellings));
                spellings
            }
        };
        let hidden = |spelling: &str| {
            let head = spelling.split('/').next().unwrap_or_default();
            reader.locals.iter().any(|local| local.hint() == Some(head))
        };

        spellings.iter().find(|spelling| !hidden(spelling)).cloned()
    }
}

impl Spelling {
    /// The faithful spelling under `syntax`: core's own names, every universe shown, and each intrinsic under the root `syntax` mounts `/sys` at. Every other spelling is this one with axes set.
    pub fn new(syntax: &SyntaxRegistry) -> Self {
        Self::rooted(syntax.roots.sys)
    }

    /// The faithful spelling under this one's root: core's own names, nothing abbreviated, every universe shown — what a report falls back to where its reader's spelling would write two different terms alike.
    pub fn unabbreviated(&self) -> Self {
        Self::rooted(self.sys)
    }

    /// The faithful spelling writing each intrinsic under `sys`.
    fn rooted(sys: &'static str) -> Self {
        Self {
            sys,
            pretty: None,
            shorten: None,
            erase_universes: false,
            nominal_plicities: Vec::new(),
            anonymous_metavars: false,
            string_literal: None,
            stated_proofs: false,
            names: None,
            reader: ReaderPosition::default(),
            members: Vec::new(),
            translated: false,
            declined: Rc::default(),
            core_text: false,
            whole: false,
            as_text: false,
            shares: false,
            shared: None,
            group: None,
            keys: Rc::default(),
            form_scope: None,
            only: None,
        }
    }

    /// The root every intrinsic is written under.
    pub fn sys(&self) -> &'static str {
        self.sys
    }

    /// Rename local binders to source-style names (axis (a)).
    pub fn with_pretty_names(mut self, rename: Rc<Rename>) -> Self {
        self.pretty = Some(rename);
        self
    }

    /// Suppress universe instances and metavariable-headed levels (axis (c)).
    pub fn with_erased_universes(mut self) -> Self {
        self.erase_universes = true;
        self
    }

    /// Show universe instances again, undoing axis (c).
    ///
    /// For the one report that cannot afford the suppression: two terms differing in nothing but their instances render as the same string, so a mismatch between them says `X ≠ X` and carries no information at all. A consumer that has detected that case re-renders under this.
    pub fn with_shown_universes(mut self) -> Self {
        self.erase_universes = false;
        self
    }

    /// Spell every metavariable as a bare `?` (axis (e)).
    pub fn with_anonymous_metavars(mut self) -> Self {
        self.anonymous_metavars = true;
        self
    }

    /// Write the proof an intrinsic holds of its bound wherever it is no place left to elaboration (axis (i)): for a term the elaborator's walk wrote for its reader, which holds a place for each proof elaboration proves again there.
    pub fn with_stated_proofs(mut self) -> Self {
        self.stated_proofs = true;
        self
    }

    /// Render for a reader standing at `position` (axis (b)'s owner and axis (h)'s witness scope).
    pub fn for_reader(mut self, position: ReaderPosition) -> Self {
        self.reader = position;
        self.declined = Rc::default();
        self
    }

    /// Whether a term rendered under this spelling since its reader was placed is one the reader's printer declined, and so printed as the compiler holds it. What a report reads to say so.
    pub fn declined(&self) -> bool {
        self.declined.get()
    }

    /// Where this render's reader stands.
    pub fn reader(&self) -> &ReaderPosition {
        &self.reader
    }

    /// Spell every global as resolution would find it from the reader's position (axis (b) for a reader).
    pub fn with_reader_names(mut self, names: Rc<ReaderNames>) -> Self {
        self.names = Some(names);
        self
    }

    /// The name the reader reaches `global` by, `None` inside where they reach it by none. `None` outside where no reader's names are set: spelling a name for a reader is resolution in reverse ([`spell()`](crate::spell())), past a local in scope that hides a spelling.
    fn read(&self, global: &Global) -> Option<Option<String>> {
        let names = self.names.as_ref()?;

        Some(names.spell(&self.reader, global))
    }

    /// Spell a certified string literal as its own text (axis (f)). `name` is the `Str` declaration a literal's head carries — [`SyntaxRegistry`]'s, since this crate may not spell it.
    pub fn with_string_literals(mut self, name: Global) -> Self {
        self.string_literal = Some(name);
        self
    }

    /// Shorten globals and mark nominal families against the lexicons of a reader's scope (axes (b) and (d)): `own`, the reader's unit's, over `scope`, each where its unit keeps it. Nothing is built over the scope: a name is looked up in each unit's own tables when a render asks.
    pub fn with_lexicons(mut self, own: &Lexicon, scope: &[&Lexicon]) -> Self {
        let around = scope.iter().map(|unit| Rc::clone(&unit.symbols));
        self.shorten = Some(Rc::new(Shorten::over(Rc::clone(&own.symbols), around)));
        self.nominal_plicities = std::iter::once(own)
            .chain(scope.iter().copied())
            .map(|unit| Rc::clone(&unit.plicities))
            .collect();
        self.members = std::iter::once(own)
            .chain(scope.iter().copied())
            .map(|unit| Rc::clone(&unit.members))
            .collect();
        self
    }

    /// The name a reader writes `global` by, for a printer that declines what no program writes where the reader stands: `None` where a reader is placed and reaches it by none, and the display spelling ([`Spelling::symbol`]) where no reader is.
    pub fn reached(&self, global: &Global) -> Option<String> {
        match self.read(global) {
            Some(spelled) => spelled,
            None => Some(self.symbol(global)),
        }
    }

    /// The display spelling of a global (axis (b)) — for a reader, as resolution would find it from where they stand, and in full where it cannot, since a suffix nothing resolves is a different program; without one, shortened against the module's other symbols when that is unambiguous, and in full otherwise. Globals never take axis (a)'s rename: their spelling is a path a programmer wrote, not a minted hint.
    pub fn symbol(&self, name: &Global) -> String {
        if let Some(spelled) = self.read(name) {
            return spelled.unwrap_or_else(|| name.faithful().to_string());
        }
        self.shorten
            .as_ref()
            .and_then(|shorten| shorten.get(name))
            .unwrap_or_else(|| name.faithful().to_string())
    }

    /// The display spelling of a local binder: its pretty rename (axis (a)), falling back to its minting hint. A name in neither renders verbatim. A declaration is spelled by [`Spelling::symbol`].
    pub fn label(&self, name: &Free) -> String {
        self.pretty
            .as_ref()
            .and_then(|rename| rename.get(name).cloned())
            .unwrap_or_else(|| match name.hint() {
                Some(hint) => hint.to_string(),
                None => name.faithful().to_string(),
            })
    }

    /// The declared plicities of `name`'s arguments — parameters then indices, in the order a use site supplies them — or `None` when the declaration is not in this spelling's table, in which case an applied family renders unmarked.
    pub fn nominal_marks(&self, name: &Global, arity: usize) -> Option<&[Plicity]> {
        let marks = self
            .nominal_plicities
            .iter()
            .find_map(|unit| unit.get(name))?;
        // A declaration whose vector does not match the occurrence is not one this can speak about: render flat rather than mark the wrong argument.
        (marks.len() == arity).then_some(marks.as_slice())
    }

    /// The fields `structure` declares, in slot order, each under its mark and with its label where it has one: what a projection out of its value and an entry of its literal are written by. `None` where no unit of the spelling's scope declares it.
    pub fn structure_fields(&self, structure: &Global) -> Option<&[(Plicity, Option<String>)]> {
        self.members
            .iter()
            .find_map(|unit| unit.fields.get(structure))
            .map(|fields| fields.as_slice())
    }

    /// The marks `family`'s constructor `tag` is called by, in order: the family's parameters, every one hidden, then its payload, which is the tail a constructor's value holds.
    pub fn payload_marks(&self, family: &Global, tag: &Atom) -> Option<&[Plicity]> {
        self.members
            .iter()
            .find_map(|unit| unit.payloads.get(family))?
            .iter()
            .find(|(declared, _)| declared == tag)
            .map(|(_, marks)| marks.as_slice())
    }

    /// A built-in type or operation, named by the path under `/sys` a reader's spelling writes it by — a carrier's type `X` at `X/X`, an operation at its own path — spelled for the reader where one is set and the declaration reaches them, and by that path otherwise.
    pub(crate) fn intrinsic_symbol(&self, path: &str) -> String {
        self.read(&intrinsic_global(self.sys, path))
            .flatten()
            .unwrap_or_else(|| path.to_string())
    }

    /// The word `name` is written by where it binds: its spelling, and none for a hintless binder nothing reads, to which the rename gave no word, which is written `_`.
    pub(crate) fn word(&self, name: &Free) -> Option<String> {
        let renamed = self
            .pretty
            .as_ref()
            .is_some_and(|rename| rename.get(name).is_some());
        (name.hint().is_some() || renamed).then(|| self.label(name))
    }

    /// This spelling with every binder of `term` under a word of its own (axis (a)), where it was handed no rename: what a render with no reader writes binders by, so a binder minted with no hint is written as a word and never as the index it was minted under.
    pub(crate) fn with_words<T: Printable>(self: &Rc<Self>, term: &T) -> Rc<Self> {
        match self.pretty {
            Some(_) => Rc::clone(self),
            None => {
                let (rename, shared) = renamed(&display_names(term), self);
                let mut words = (**self).clone().with_pretty_names(Rc::new(rename));
                words.shared = shared.map(Rc::new);
                Rc::new(words)
            }
        }
    }

    /// This spelling with every binder `render` opens under a word of its own, where it was handed no rename: [`Spelling::with_words`] for a render that writes several terms in one naming, a declaration's head and its cases, whose dry run is the render itself. `terms` are what it writes, whose names no word may read like.
    ///
    /// The dry run builds a shown tree whatever the render it stands for builds: it writes each binder by its label before any rename, which only a shown tree holds.
    pub(crate) fn with_words_of<T: Printable, R>(
        self: &Rc<Self>,
        terms: &[T],
        render: impl Fn(Frame) -> R,
    ) -> Rc<Self> {
        if self.pretty.is_some() {
            return Rc::clone(self);
        }
        let mint = Minting::recording();
        mint.allow_all(terms);
        render(Frame::new(self, &mint));
        let shared = mint.shared_nodes(&self.keys);
        let recorded = mint
            .recorded
            .expect("a recording mint records")
            .into_inner();
        let mut shown = terms
            .iter()
            .flat_map(|term| term.mentions().iter().copied().collect::<Vec<_>>())
            .map(|name| DisplayKey::mentioned(&name))
            .collect::<BTreeSet<_>>();
        shown.extend(recorded.names);
        let rename = assign(&shown, &recorded.tuple_labels, self);
        let mut words = (**self).clone().with_pretty_names(Rc::new(rename));
        words.shared = shared.map(Rc::new);

        Rc::new(words)
    }

    /// The certified-string declaration (axis (f)), where one is set.
    pub fn string_declaration(&self) -> Option<&Global> {
        self.string_literal.as_ref()
    }

    /// Whether the proof an intrinsic holds is written where it is no place left to elaboration (axis (i)).
    pub fn states_proofs(&self) -> bool {
        self.stated_proofs
    }

    /// Whether universe instances are left out (axis (c)): what a reader's printer asks before it writes a term, since no program writes one.
    pub fn erases_universes(&self) -> bool {
        self.erase_universes
    }

    /// Whether every metavariable is written as a bare `?` (axis (e)).
    pub fn anonymizes_metavariables(&self) -> bool {
        self.anonymous_metavars
    }

    /// Whether a term is written in Curios/Core proper, every field it holds stated, rather than in its reader's spelling ([`Spelling::core_text`]).
    pub fn writes_core_text(&self) -> bool {
        self.core_text
    }

    /// Whether a term is written whole, eliding nothing, as Curios/Core a reader reads back is.
    pub fn writes_whole(&self) -> bool {
        self.whole
    }

    /// Whether Curios/Core is written as a text of its own, a decorator above what it decorates where the two do not fit one line.
    pub fn writes_as_text(&self) -> bool {
        self.as_text
    }

    /// The width a render under this spelling lays its groups out against: a text's is the workspace's line width, and a term a sentence quotes has none unless its caller sets one ([`Spelled::within`]).
    fn width(&self) -> Option<usize> {
        self.as_text.then_some(MAX_LINE_WIDTH)
    }

    /// The spelling Curios/Core proper is written in: every global by its absolute path and every field a node holds stated, so what it writes reads back as the term. A spelling a reader is handed writes a term in that reader's spelling instead: no decorator, an intrinsic by its surface name, a level metavariable as `?u1`.
    pub fn core_text(syntax: &SyntaxRegistry) -> Self {
        Self {
            core_text: true,
            ..Self::new(syntax)
        }
    }

    /// This spelling writing every term whole, eliding nothing, as Curios/Core a reader reads back is written: a dump is read about the compiler and bounded as a report is, since a term's tree can outgrow any print — a tower of sixty pairs is a type of 2⁶⁰ leaves.
    ///
    /// Curios/Core a reader reads back is Curios/Core proper written as a text of its own, so this spelling is one too, and what it writes is Curios/Core's own tree ([`CoreText`]), which holds no form a reader does not read: no `…`, no reader's token, nothing a print shows alone.
    pub fn written_whole(mut self) -> Self {
        self.whole = true;
        self.core_text = true;
        self.as_text = true;
        self
    }

    /// This spelling naming, in a whole write, each node with children a render meets more than once: its first occurrence under `#{share = k}` and every later one as `#{shared = k} _`, which a reader hands back as that node. A term whose tree outgrows its graph — a tower of sixty pairs over one pair below — is written in its graph's size and read back as the same graph. Nodes are met as the render meets them, after each binder it opens, and a node equal to one met before is that node, so a graph that opening a binder copies is written as the graph it was. A render under no other spelling writes nothing differently.
    pub fn with_sharing(mut self) -> Self {
        self.shares = true;
        self
    }

    /// This spelling writing the members of a group item, each opened at its local of `members`: what the group binds is written as the member at the group's own instance, as a reader names it, and what names a member otherwise is an instance of it, which a reader would read as the group's binder unless told.
    fn grouping(&self, members: impl IntoIterator<Item = (Free, Instance)>) -> Self {
        Self {
            group: Some(Rc::new(members.into_iter().collect())),
            ..self.clone()
        }
    }

    /// The member of the group item being written that `local` stands for, at the group's own instance, where it stands for one.
    pub fn group_member(&self, local: &Free) -> Option<&Instance> {
        self.group.as_ref().and_then(|group| group.get(local))
    }

    /// Whether `name` is a member of the group item being written.
    pub fn groups(&self, name: &Global) -> bool {
        self.group
            .as_ref()
            .is_some_and(|group| group.values().any(|member| member.name == *name))
    }

    /// This spelling where a print begins: the first node it names is keyed `0`.
    fn begun(&self) {
        self.keys.set(0);
    }

    /// This spelling writing Curios/Core as a text of its own — a `.crsc`, a dump — rather than a term a sentence quotes, as a certifier's refusal does: a decorated term stays on the line it is reached on where it fits there whole, and otherwise its decorator takes a line of its own and what it decorates the line beneath at its indentation, a level deeper where the decorator follows something else on its line; the text is rendered at [`MAX_LINE_WIDTH`], which decides what fits.
    pub fn written_as_text(mut self) -> Self {
        self.as_text = true;
        self
    }

    /// This spelling with `scope` to write a test's and a foreign row's forms against.
    pub fn with_form_scope(mut self, scope: Rc<FormScope>) -> Self {
        self.form_scope = Some(scope);
        self
    }

    /// This spelling writing, of a module, the items declaring one of `names` and no other: one printer for a module and for a declaration's part of it, the module still what each item is written in.
    pub fn narrowed_to(mut self, names: BTreeSet<Global>) -> Self {
        self.only = Some(Rc::new(names));
        self
    }

    /// How a certifier refusal of `definitions` is written: as Curios/Core proper ([`Spelling::core_text`]), a refusal being read about the compiler, with globals shortened against the lexicons of its unit and of `scope` (axis (b)), a nominal family's implicit parameters marked (axis (d)), a `Str` literal as its text (axis (f)) — and every universe shown, unlike an elaboration diagnostic, since a certifier refusal is often about the universes.
    pub fn for_refusal(
        definitions: &Definitions,
        scope: &[&Lexicon],
        syntax: &SyntaxRegistry,
    ) -> Self {
        // A module carries only its own declarations, so the spelling is told what its environment put in scope, which each unit in scope says by the lexicon it keeps.
        let own = definitions.lexicon();

        Self::core_text(syntax)
            .with_lexicons(&own, scope)
            .with_string_literals(Global::Authored(syntax.string.string.qualifier()))
    }

    /// Print a term shown to a reader as a program writes it, translated back to the surface tree, and as the compiler holds it where the translation declines.
    pub fn with_translation(mut self) -> Self {
        self.translated = true;
        self
    }
}

/// A value paired with the [`Spelling`] it renders under — the parameter channel `Display::fmt` does not have. Produced by [`Spellable::spelled`] and [`Faithful::faithful`].
pub struct Spelled<'a, T> {
    value: &'a T,
    spelling: Rc<Spelling>,
    width: Option<usize>,
}

impl<'a, T> Spelled<'a, T> {
    fn new(value: &'a T, spelling: &Rc<Spelling>) -> Self {
        Self {
            value,
            spelling: Rc::clone(spelling),
            width: spelling.width(),
        }
    }

    /// Render within `width` columns: the printer's groups fit or break against the target instead of the unbounded flat layout a plain render keeps. Diagnostics printing large terms go through this.
    pub fn within(mut self, width: usize) -> Self {
        self.width = Some(width);
        self
    }

    fn value(&self) -> &'a T {
        self.value
    }

    fn spelling(&self) -> &Rc<Spelling> {
        &self.spelling
    }

    fn width(&self) -> Option<usize> {
        self.width
    }
}

/// The terms a report renders, gathered so [`build_rename`] can spell every name any of them shows: what they mention, and the binders a render of each opens — which only a render can say, since a scope remembers a binder's hint and not its identity.
#[derive(Debug, Clone)]
pub struct DisplayNames<T = Term> {
    terms: Vec<T>,
    mentioned: BTreeSet<Mention>,
}

impl<T> Default for DisplayNames<T> {
    fn default() -> Self {
        Self {
            terms: Vec::new(),
            mentioned: BTreeSet::new(),
        }
    }
}

impl<T: Printable> DisplayNames<T> {
    /// Add `term` to what the report renders.
    pub fn add(&mut self, term: &T) {
        self.mentioned.extend(term.mentions().iter().copied());
        self.terms.push(term.clone());
    }
}

/// The names a render of `term` shows ([`DisplayNames::add`]).
pub fn display_names<T: Printable>(term: &T) -> DisplayNames<T> {
    let mut names = DisplayNames::default();
    names.add(term);
    names
}

/// Give every name a report shows a clean display spelling: a local its hint — or `x` where it was minted hintless — suffixed `hint2`, `hint3`, … when several distinct names would otherwise render alike, or would shadow a global's displayed rendering. The result is unambiguous by construction, so no rendered name is ever silently shared between two binders of one term.
///
/// **The binders are met by rendering.** Each term is rendered once under `spelling` into nothing, by the same printer and so in the same order, and the labels that dry run mints are the ones the real render mints — see `Minting`. `spelling` is the one the same render will apply, standing where its reader does: a global is reserved under the rendering it actually displays ([`Spelling::symbol`]), since a full path — never a bare identifier — is unshadowable by construction, while a bare label a reader reaches is exactly what a binder hint can read like.
///
/// A hintless entry's `x` is consulted only where something references the binder — the label sites spell an unreferenced unnameable binder `_` (or elide it) without the map. Hinted names are assigned first, so a synthesized `x` can never steal the spelling from a binder actually written `x`.
///
/// A tuple label is the exception: it is part of its tuple type's identity, so it keeps the spelling it was written with before anything else is assigned, and a binder that would read like it is the one suffixed where the label would capture it (`captures`) — a function's parameter `frame` that a later field of its result reads beside that result's field `frame` reads `frame2`, since a parameter's name is no part of its type. A binder the label cannot capture keeps its hint beside it, the two never naming one another. Two labels may therefore read alike, which is what their types say.
pub fn build_rename<T: Printable>(names: &DisplayNames<T>, spelling: &Spelling) -> Rename {
    renamed(names, spelling).0
}

/// [`build_rename`], with the nodes its dry run met more than once where it renders one term under [`Spelling::with_sharing`]: what the render of that term names.
fn renamed<T: Printable>(
    names: &DisplayNames<T>,
    spelling: &Spelling,
) -> (Rename, Option<SharedNodes>) {
    let spelling = Rc::new(spelling.clone());
    let mut shared = None;
    let mut shown = names
        .mentioned
        .iter()
        .map(DisplayKey::mentioned)
        .collect::<BTreeSet<_>>();
    let mut tuple_labels = BTreeMap::<DisplayKey, BTreeSet<DisplayKey>>::new();
    for term in &names.terms {
        let mint = Minting::recording();
        print_minting(term.clone(), &spelling, &mint);
        // A render meets one term's children in order from its own start, so what a dry run met again is the render's to name only where the render is of that one term.
        if let [_] = names.terms.as_slice() {
            shared = mint.shared_nodes(&spelling.keys);
        }
        let recorded = mint
            .recorded
            .expect("a recording mint records")
            .into_inner();
        shown.extend(recorded.names);
        for (label, scope) in recorded.tuple_labels {
            tuple_labels.entry(label).or_default().extend(scope);
        }
    }

    (assign(&shown, &tuple_labels, &spelling), shared)
}

/// The spellings [`build_rename`] assigns, over the names a report shows and the tuple labels among them. `shown` is sorted, so the assignment is deterministic: a free variable before the binders a render minted, and those in the order a render meets them.
fn assign(
    shown: &BTreeSet<DisplayKey>,
    tuple_labels: &BTreeMap<DisplayKey, BTreeSet<DisplayKey>>,
    spelling: &Spelling,
) -> Rename {
    // Declarations reserve the spelling they will display under.
    let mut used = shown
        .iter()
        .filter_map(|key| key.name.as_declaration())
        .map(|declaration| spelling.symbol(declaration))
        .collect::<BTreeSet<_>>();
    let prettifiable = shown
        .iter()
        .filter_map(|key| Some((key, key.name.as_local()?)))
        .collect::<Vec<_>>();

    let mut spellings = HashMap::new();
    let mut labels = Vec::new();
    for (label, scope) in tuple_labels {
        if let Some(hint) = label.name.as_local().and_then(Free::hint) {
            spellings.insert(*label, hint.to_string());
            labels.push((hint, label, scope));
        }
    }
    // A spelling is taken where another name holds it, or a label holds it that would capture the binder `key`.
    let taken = |used: &BTreeSet<String>, candidate: &str, key: &DisplayKey| {
        used.contains(candidate)
            || labels
                .iter()
                .any(|(hint, label, scope)| *hint == candidate && captures(label, scope, key))
    };

    let (hinted, hintless) = prettifiable
        .into_iter()
        .filter(|(key, _)| !spellings.contains_key(*key))
        .partition::<Vec<_>, _>(|(_, local)| local.hint().is_some());

    // Where each hint's search for a free suffix resumes. Every suffix below it was found taken, and a taken spelling stays taken, so a search begun again for each binder would re-ask what is known — for the like-named binders a large type opens, the square of how many there are.
    let mut resume: HashMap<&str, u32> = HashMap::new();
    for (key, local) in hinted {
        let hint = local.hint().expect("a hinted binder has a hint");
        let next = resume.entry(hint).or_insert(2);
        let mut candidate = hint.to_string();
        while taken(&used, &candidate, key) {
            candidate = format!("{hint}{next}");
            *next += 1;
        }
        used.insert(candidate.clone());
        spellings.insert(*key, candidate);
    }
    // A binder no source names is spelled as the printer's, never as a name its author could have written. One bound inside the shown term, which a reader may copy into source, takes the least `x0`, `x1`, … no other spelling holds, so the term pastes. One that stands free in it is `?⁰`, `?¹`, …: an identifier may hold a digit of any form, so `x0` or `x¹` could be a name the author bound, and `?` is no identifier character.
    let (bound, free) = hintless
        .into_iter()
        .partition::<Vec<_>, _>(|(_, local)| local.index() >= PRINTED);
    let mut next = 0;
    for (key, _) in bound {
        let mut candidate = format!("x{next}");
        while taken(&used, &candidate, key) {
            next += 1;
            candidate = format!("x{next}");
        }
        next += 1;
        used.insert(candidate.clone());
        spellings.insert(*key, candidate);
    }
    for (number, (key, _)) in free.into_iter().enumerate() {
        spellings.insert(*key, format!("?{}", superscript(number)));
    }
    Rename { spellings }
}

/// Whether the tuple label `label`, whose scope mentions `scope`, would capture the binder `key` were the two spelled alike: where its scope mentions the binder, which would read there as the label, and where the binder is one a render opened after the label, which may stand inside that scope and hide the label from what the binder holds.
fn captures(label: &DisplayKey, scope: &BTreeSet<DisplayKey>, key: &DisplayKey) -> bool {
    if scope.contains(key) {
        return true;
    }
    match (label.name.as_local(), key.name.as_local()) {
        (Some(label), Some(binder)) => Minting::opened(binder) && binder.index() > label.index(),
        _ => false,
    }
}

/// `number` in superscript digits, as a free binder no source names is numbered.
fn superscript(number: usize) -> String {
    const DIGITS: [char; 10] = ['⁰', '¹', '²', '³', '⁴', '⁵', '⁶', '⁷', '⁸', '⁹'];
    let mut digits = Vec::new();
    let mut rest = number;
    loop {
        digits.push(DIGITS[rest % 10]);
        rest /= 10;
        if rest == 0 {
            break;
        }
    }
    digits.into_iter().rev().collect()
}

/// Each global's shortest `/`-suffix that no other global in scope shares — the name it has in scope, since Curios has no `use … as` aliasing, so an in-scope name is always a suffix. Only a name that actually shortens has one; an ambiguous (or single-segment) name keeps its full path.
///
/// **Answered when a render asks, from the symbols each unit keeps.** A scope's units declare disjoint names, so how many globals carry a suffix is the sum of what each unit counted for itself, and nothing is made for a scope.
///
/// **A reader's own unit is a tier of its own**: a declaration sitting directly in it takes its bare label before anything around it may compete for the suffix. The tier exists because a segment-suffix is not by itself a spelling anyone can write. `/std/Bool/Holds` is reachable as `Bool/Holds` and in full, never as a bare `Holds` — reaching it needs a `use` naming `Holds` itself, which only a reader's spelling ([`ReaderNames`]) can see. Counting the suffix it cannot claim against a reader's own root-declared `Holds` would tie the two, so *neither* would shorten, and the name the reader had just written would be reported in full.
///
/// Only a single-segment name gets the claim, because only its bare label is writable: reaching a reader's own `/Vec/nil` needs `Vec/nil` or an import just as the environment's does, so a nested own name has no better title to `nil` than the shared contest gives it. Handing it one would spell a goal candidate — `? ≈ nil()` — that the reader could not paste.
#[derive(Debug, Default)]
pub struct Shorten {
    own: Rc<Symbols>,
    scope: Vec<Rc<Symbols>>,
}

impl Shorten {
    /// Over `own`, the symbols of the unit a reader stands in, and `scope`, those of each unit around it.
    pub fn over(own: Rc<Symbols>, scope: impl IntoIterator<Item = Rc<Symbols>>) -> Self {
        Self {
            own,
            scope: scope.into_iter().collect(),
        }
    }

    /// The spelling `name` shortens to, where it shortens.
    pub fn get(&self, name: &Global) -> Option<String> {
        let own = self.own.contains(name);
        if !own && !self.scope.iter().any(|unit| unit.contains(name)) {
            return None;
        }
        // Two single-segment names cannot collide — one label, one declaration — so this needs no ambiguity test of its own.
        if own && let Some([label]) = name.qualifier().map(Qualifier::segments) {
            return Some(label.clone());
        }

        // How many distinct globals carry a segment-suffix.
        let carried = |suffix: &str| {
            let counted = |unit: &Rc<Symbols>| unit.carrying(suffix);

            counted(&self.own) + self.scope.iter().map(counted).sum::<usize>()
        };
        // A bare label a declaration at the root of the reader's own unit has taken.
        let claimed = |suffix: &str| {
            !suffix.contains('/')
                && self
                    .own
                    .contains(&Global::Authored(Qualifier::from([suffix])))
        };
        let rendered = name.faithful().to_string();

        suffixes_of(name)
            .into_iter()
            .find(|suffix| carried(suffix) == 1 && !claimed(suffix))
            .filter(|shortest| shortest.len() < rendered.len())
    }
}

/// Where the identities a render mints for the binders it opens begin: above every index a compilation mints, which counts up from zero one binder at a time and does not reach half of a `u64` in any computation that ends.
const PRINTED: u64 = 1 << 63;

/// The first identity a group item's members are opened at when it is written, below every one a render opens and above every one a module holds.
const GROUPED: u64 = 1 << 61;

/// The fewest child documents a render may build, whatever its term: a report's worth of reading.
const RENDER_FLOOR: u64 = 5_000;

/// How many child documents a render may build for each distinct node of its term. A term is a graph and its print is that graph's tree, so a render is allowed its graph this many times over and elides past that: a term that shares little prints whole, and one whose tree outgrows its graph by more — a chain of `let`s each naming the one before it twice — prints its beginning.
///
/// Set above the largest ratio of tree to graph a definition of the standard library has, with as much room again (the bench's `printed_tree_measurements`), so every definition of `/std` prints whole.
const RENDER_PER_NODE: u64 = 128;

/// How one render labels the binders it opens. A scope remembers a binder's hint, never its identity, so the render mints one: the `k`th binder it opens is `PRINTED + k` under its hint. A dry run over the same term under the same spelling opens the same binders in the same order, which is how [`build_rename`] spells them before the render that uses the spellings.
#[derive(Default)]
pub struct Minting {
    next: Cell<u64>,
    /// How many child documents this render may still build — see [`RENDER_PER_NODE`].
    allowance: Cell<u64>,
    /// What a dry run minted, when this is one.
    recorded: Option<RefCell<Recorded>>,
    /// How many children this render has met, in the order it meets them, which a dry run and the render it stands for share: where a render under [`Spelling::with_sharing`] meets a node is how it knows the node ([`SharedNodes`]).
    children: Cell<usize>,
    /// What a dry run under [`Spelling::with_sharing`] has met so far.
    meeting: RefCell<Meeting>,
    /// The terms this render was allowed, by identity: a render names what its own dry run met, and another render under the same words names nothing ([`SharedNodes::roots`]).
    roots: RefCell<Vec<usize>>,
}

/// What a dry run under [`Spelling::with_sharing`] meets: each child as the node equal to it it met first, and where it met one again.
#[derive(Default)]
struct Meeting {
    /// The node each child is equal to, the first met of the ones alike: a child a binder's opening copied is the node it copies, and a node is known by the one it is equal to, which this keeps alive.
    canonical: Sharing,
    /// Where each node was first met, by its canonical node's identity.
    first: HashMap<usize, usize>,
    /// Where a node was met again, with where it was first met.
    again: Vec<(usize, usize)>,
}

/// The nodes a render under [`Spelling::with_sharing`] names, by where it meets each: its first occurrence named under its key, and each later one written as that key.
pub struct SharedNodes {
    /// The terms the dry run was of, by identity: the render of the same terms is the one these places are its.
    roots: Vec<usize>,
    named: HashMap<usize, u64>,
    again: HashMap<usize, u64>,
}

/// How a render meets the next child it writes.
pub enum Occurrence {
    /// Not named: written as it stands.
    Written,
    /// The first occurrence of a node met again: written under its key.
    Named(u64),
    /// A node met before: written as its key, and not descended into.
    Again(u64),
}

/// What a dry run met: every name it showed, and which of the labels it minted are a tuple type's, each beside the names its scope mentions.
#[derive(Default)]
struct Recorded {
    names: BTreeSet<DisplayKey>,
    tuple_labels: BTreeMap<DisplayKey, BTreeSet<DisplayKey>>,
}

impl Minting {
    fn recording() -> Self {
        Self {
            recorded: Some(RefCell::new(Recorded::default())),
            ..Self::default()
        }
    }

    /// How this render meets `term`, the next child it writes, under `spelling`: as it stands, or under the key a node it meets more than once is named by. A dry run under [`Spelling::with_sharing`] knows a child by the node it is equal to and descends into none it met before; a render names what its dry run met again. A node with no child is never named, since naming it costs what writing it does.
    pub fn occurrence<T: Printable>(&self, term: &T, spelling: &Spelling) -> Occurrence {
        if !(spelling.shares && spelling.whole) {
            return Occurrence::Written;
        }
        let at = self.children.get();
        self.children.set(at + 1);
        if !term.has_children() {
            return Occurrence::Written;
        }
        if self.recorded.is_some() {
            let mut meeting = self.meeting.borrow_mut();
            let identity = term.canonical(&meeting.canonical);
            return match meeting.first.get(&identity).copied() {
                Some(first) => {
                    meeting.again.push((at, first));
                    Occurrence::Again(0)
                }
                None => {
                    meeting.first.insert(identity, at);
                    Occurrence::Written
                }
            };
        }
        let Some(shared) = spelling
            .shared
            .as_ref()
            .filter(|shared| shared.roots == *self.roots.borrow())
        else {
            return Occurrence::Written;
        };
        match (shared.again.get(&at), shared.named.get(&at)) {
            (Some(key), _) => Occurrence::Again(*key),
            (None, Some(key)) => Occurrence::Named(*key),
            (None, None) => Occurrence::Written,
        }
    }

    /// What this dry run met more than once, each first occurrence keyed from `keys` on in the order the render meets them, `keys` left past the last; nothing where it met nothing again.
    fn shared_nodes(&self, keys: &Cell<u64>) -> Option<SharedNodes> {
        let meeting = self.meeting.borrow();
        if meeting.again.is_empty() {
            return None;
        }
        let firsts = meeting
            .again
            .iter()
            .map(|(_, first)| *first)
            .collect::<BTreeSet<_>>();
        let named = firsts
            .into_iter()
            .zip(keys.get()..)
            .collect::<HashMap<_, _>>();
        keys.set(keys.get() + named.len() as u64);
        let again = meeting
            .again
            .iter()
            .map(|(at, first)| (*at, named[first]))
            .collect();

        Some(SharedNodes {
            roots: self.roots.borrow().clone(),
            named,
            again,
        })
    }

    /// Allow a render of `term` its child documents: its graph [`RENDER_PER_NODE`] times over, and never fewer than [`RENDER_FLOOR`].
    fn allow<T: Printable>(&self, term: &T) {
        *self.roots.borrow_mut() = vec![term.identity()];
        let nodes = u64::try_from(term.distinct_nodes()).unwrap_or(u64::MAX);
        self.allowance
            .set(RENDER_FLOOR.max(RENDER_PER_NODE.saturating_mul(nodes)));
    }

    /// Allow a render of `terms` together their child documents, as [`Minting::allow`] allows one term's.
    pub fn allow_all<T: Printable>(&self, terms: &[T]) {
        *self.roots.borrow_mut() = terms.iter().map(Printable::identity).collect();
        let nodes = terms
            .iter()
            .map(|term| u64::try_from(term.distinct_nodes()).unwrap_or(u64::MAX))
            .fold(0, u64::saturating_add);
        self.allowance
            .set(RENDER_FLOOR.max(RENDER_PER_NODE.saturating_mul(nodes)));
    }

    /// Spend one child document on `term`, answering whether it is elided instead: the allowance is spent and `term` has children a document would go on into. A term with no subterm is never elided, since naming it costs what eliding it would; a numeral past zero has one, the base its successors stand on, and is elided with the rest.
    pub fn elides<T: Printable>(&self, term: &T) -> bool {
        match self.allowance.get().checked_sub(1) {
            Some(left) => {
                self.allowance.set(left);
                false
            }
            None => term.has_children(),
        }
    }

    /// Whether `local` is a binder a render opened, rather than a local of the term it writes: a render labels each binder it opens past every identity a compilation mints.
    pub fn opened(local: &Free) -> bool {
        local.index() >= PRINTED
    }

    /// The next binder's identity, rendering as `hint`.
    fn local(&self, hint: Option<Symbol>) -> Free {
        let position = self.next.get();
        self.next.set(position + 1);
        let index = PRINTED
            .checked_add(position)
            .expect("a render opens fewer binders than a compilation could mint");
        Free::local_hinted(index, hint)
    }

    fn record(&self, name: &Free) {
        if let Some(recorded) = &self.recorded {
            recorded.borrow_mut().names.insert(DisplayKey::of(name));
        }
    }

    /// Record the labels of one tuple type, each beside its field's type as the render opened it, as labels that keep the spelling they were written with — see [`build_rename`]. A label's scope is the fields after it, so what it would capture is the locals their types mention.
    pub fn note_tuple_labels<T: Printable>(&self, fields: &[(Free, T)]) {
        let Some(recorded) = &self.recorded else {
            return;
        };
        let mut recorded = recorded.borrow_mut();
        let mut scope = BTreeSet::new();
        for (label, type_) in fields.iter().rev() {
            recorded
                .tuple_labels
                .entry(DisplayKey::of(label))
                .or_default()
                .extend(scope.iter().copied());
            scope.extend(type_.mentions().locals().map(DisplayKey::of));
        }
    }

    /// The label the next binder a render opens is printed under: the identity minted from where the render meets it and the hint its scope remembers — none for a `constant` scope, which never had binders written.
    pub fn label<P: Copy>(&self, label: Option<&Label<P>>) -> Free {
        let name = self.local(label.and_then(Label::hint_symbol));
        self.record(&name);
        name
    }

    /// The label the binder `cursor` stands at is opened under.
    pub fn cursor_label<T: Printable, B: Bound<T>>(&self, cursor: &Cursor<'_, B, T>) -> Free {
        self.label(cursor.label())
    }

    /// Every binder of `scope`, labelled in order.
    pub fn scope_labels<A: Arity, B, P: Copy + Default + PartialEq>(
        &self,
        scope: &Scope<A, B, P>,
    ) -> Vec<Free> {
        scope.label_iter().map(|label| self.label(label)).collect()
    }

    /// Every payload binder of `arm`, labelled in order.
    pub fn arm_labels<T: Printable>(&self, arm: &InductArm<T>) -> Vec<Free> {
        arm.label_iter().map(|label| self.label(label)).collect()
    }

    /// A mint a reader's printer is tried on: it labels from where this one stands and records as this one does, under an allowance of its own, so a term the printer declines leaves this mint as it was.
    fn attempt<T: Printable>(&self, term: &T) -> Self {
        let attempt = Self {
            next: Cell::new(self.next.get()),
            allowance: Cell::new(0),
            recorded: self.recorded.as_ref().map(|_| RefCell::default()),
            ..Self::default()
        };
        attempt.allow(term);
        attempt
    }

    /// Take up what `attempt` labelled and recorded: the render it stood for is the one this mint's is.
    fn adopt(&self, attempt: Self) {
        self.next.set(attempt.next.get());
        if let (Some(recorded), Some(attempted)) = (&self.recorded, attempt.recorded) {
            let attempted = attempted.into_inner();
            let mut recorded = recorded.borrow_mut();
            recorded.names.extend(attempted.names);
            recorded.tuple_labels.extend(attempted.tuple_labels);
        }
    }
}

/// A name as a rename tells it apart from the others: any name by itself, and a label a render minted by its position together with its hint. Two terms of one report restart their positions, so the hint is what keeps two binders of different names apart; two of the same name in the same position share a spelling, which is harmless, since the terms are never in scope of each other.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct DisplayKey {
    name: Mention,
    hint: Option<Symbol>,
}

impl DisplayKey {
    fn of(name: &Free) -> Self {
        let printed = name.index() >= PRINTED;
        Self {
            name: Mention::Local(*name),
            hint: printed.then(|| name.hint_symbol()).flatten(),
        }
    }

    fn mentioned(name: &Mention) -> Self {
        match name {
            Mention::Local(local) => Self::of(local),
            Mention::Declaration(_) => Self {
                name: *name,
                hint: None,
            },
        }
    }
}

/// Every name a render shows, with the spelling [`build_rename`] assigned it — what [`Spelling::with_pretty_names`] applies.
#[derive(Debug, Default)]
pub struct Rename {
    spellings: HashMap<DisplayKey, String>,
}

impl Rename {
    /// The spelling assigned to `name`, if it was among the names the rename was built over.
    pub(crate) fn get(&self, name: &Free) -> Option<&String> {
        self.spellings.get(&DisplayKey::of(name))
    }
}

/// How much of a certified string a report spells before eliding the rest.
pub const ELIDED_LITERAL_CHARACTERS: usize = 64;

/// One entry of a list or a packed literal as it is written: an element, a constant atom of a packed one, or a `..` spread of a whole run.
#[derive(Debug, Clone)]
pub enum LiteralEntry<T = Term> {
    /// A constant byte of a `Bytes` literal.
    Byte(u8),
    Item(T),
    Spread(T),
}

/// An operand [`intrinsic_form`] looks into: a literal splices an operand in, and a numeral reads its tail as zero, only where that operand is an intrinsic node itself. A Core term answers it, and so does the surface term `/sys`'s own declarations are built over, which is what lets one table write both.
pub trait IntrinsicOperand: Sized + Clone {
    /// The node this operand is, where it is one.
    fn as_intrinsic(&self) -> Option<&Intrinsic<Self>>;
}

impl IntrinsicOperand for Term {
    fn as_intrinsic(&self) -> Option<&Intrinsic> {
        match &**self {
            Subterm::Intrinsic(node) => Some(node),
            _ => None,
        }
    }
}

impl IntrinsicOperand for Lowered {
    fn as_intrinsic(&self) -> Option<&Intrinsic<Lowered>> {
        match &**self {
            Node::Core(Subterm::Intrinsic(node)) => Some(node),
            _ => None,
        }
    }
}

/// The constant atoms of a packed literal: its bytes.
fn packed_atoms<T>(packed: &Binary) -> Vec<LiteralEntry<T>> {
    packed
        .as_bytes()
        .iter()
        .map(|byte| LiteralEntry::Byte(*byte))
        .collect()
}

/// The entries of a list concatenation as the surface spells them, each as the literal's lowering reads it back: a run whose elements are all written, a nonempty literal or one with elements appended, contributes them in place; the last operand, which a concatenation reads after every other, contributes its own entries where it is a concatenation and its base spread before its element where it is an append; and anything else is a `..` spread, an empty literal among them. A concatenation computes on its first operand, so `[..[..a, ..b], ..c]` is no `[..a, ..b, ..c]` and `[..a, ..[]]` no `a` to conversion, and a print that spliced either would spell another value.
fn list_entries<T: IntrinsicOperand>(operands: Vec<T>, entries: &mut Vec<LiteralEntry<T>>) {
    let last = operands.len().saturating_sub(1);
    for (index, operand) in operands.into_iter().enumerate() {
        match list_run(&operand) {
            Some(run) if !run.is_empty() => entries.extend(run),
            _ => match operand.as_intrinsic() {
                Some(Intrinsic::ListConcat { operands, .. }) if index == last => {
                    list_entries(operands.clone(), entries);
                }
                Some(Intrinsic::ListAppend { list, item, .. }) if index == last => {
                    entries.push(LiteralEntry::Spread(list.clone()));
                    entries.push(LiteralEntry::Item(item.clone()));
                }
                _ => entries.push(LiteralEntry::Spread(operand)),
            },
        }
    }
}

/// The elements of `operand` where every one is written, a literal or a literal with elements appended, the empty literal's none among them; `None` where a value stands in it.
fn list_run<T: IntrinsicOperand>(operand: &T) -> Option<Vec<LiteralEntry<T>>> {
    match operand.as_intrinsic()? {
        Intrinsic::List { items, .. } => {
            Some(items.iter().cloned().map(LiteralEntry::Item).collect())
        }
        Intrinsic::ListAppend { list, item, .. } => {
            let mut run = list_run(list)?;
            run.push(LiteralEntry::Item(item.clone()));
            Some(run)
        }
        _ => None,
    }
}

/// [`list_entries`] for a packed concatenation: a constant operand contributes its atoms in place.
fn packed_entries<T: IntrinsicOperand>(operands: Vec<T>, entries: &mut Vec<LiteralEntry<T>>) {
    let last = operands.len().saturating_sub(1);
    for (index, operand) in operands.into_iter().enumerate() {
        match packed_run(&operand) {
            Some(run) if !run.is_empty() => entries.extend(run),
            _ => match operand.as_intrinsic() {
                Some(Intrinsic::BytesConcat { operands, .. }) if index == last => {
                    packed_entries(operands.clone(), entries);
                }
                Some(Intrinsic::BytesAppend { bytes, element, .. }) if index == last => {
                    entries.push(LiteralEntry::Spread(bytes.clone()));
                    entries.push(LiteralEntry::Item(element.clone()));
                }
                _ => entries.push(LiteralEntry::Spread(operand)),
            },
        }
    }
}

/// [`list_run`] for a packed value: its constant atoms and the atoms appended to them.
fn packed_run<T: IntrinsicOperand>(operand: &T) -> Option<Vec<LiteralEntry<T>>> {
    match operand.as_intrinsic()? {
        Intrinsic::Bytes(packed) => Some(packed_atoms(packed)),
        Intrinsic::BytesAppend { bytes, element } => {
            let mut run = packed_run(bytes)?;
            run.push(LiteralEntry::Item(element.clone()));
            Some(run)
        }
        _ => None,
    }
}

/// The `/sys` path of a float operation rounded in `rounding`: `Flt/add` in the default direction, `Flt/toward_zero/add` in another.
fn flt_rounded(rounding: Rounding, operation: &str) -> String {
    match rounding {
        Rounding::TiesToEven => format!("Flt/{operation}"),
        rounding => format!("Flt/{}/{operation}", rounding.label()),
    }
}

/// How a reader writes an intrinsic. The one table of it ([`intrinsic_form`]): this printer prints from it, a dump under the paths `/sys` declares and a report under what its reader writes, and the translation a report's term is printed through builds the surface form it names. It is written over either stage's term ([`IntrinsicOperand`]), so the surface printer writes `/sys`'s own declarations through that same translation.
#[derive(Debug, Clone)]
pub enum IntrinsicForm<T = Term> {
    /// A type former or a constant, by the path under `/sys` its declaration stands at ([`intrinsic_global`]).
    Named(&'static str),
    /// An operation called by its path under `/sys`: the type arguments it takes under `@`, then the written ones. The proof an operation carries — a bound on an index, a nonzero divisor — is no argument here: the reader never wrote one, the operator or the elaborator inserted it, and it is erased.
    Call {
        path: String,
        implicits: Vec<T>,
        explicits: Vec<T>,
    },
    /// An operation called with the proof of its bound: its type arguments under `@`, the written ones, then the proof under `@`, where its `/sys` declaration takes it. What an operation that holds a proof is written as where its reader must write the proof too ([`intrinsic_form`]'s `states`), an operator's among them, by the function the operator stands for.
    Proved {
        path: String,
        implicits: Vec<T>,
        explicits: Vec<T>,
        proof: T,
    },
    /// An operator between its two operands.
    Infix(InfixOp, T, T),
    Bool(bool),
    /// A numeral of `Nat`.
    Nat(Natural),
    /// A successor over a symbolic tail: that tail plus its literal floor, `n + 1`.
    NatAbove {
        tail: T,
        floor: Natural,
    },
    Byte(u8),
    Int(Integer),
    Flt(Floating),
    /// A packed literal, `0x[…]`: its entries in order.
    Bytes(Vec<LiteralEntry<T>>),
    /// A list literal: its entries in order.
    List(Vec<LiteralEntry<T>>),
    /// A handle the host minted at run time, which no source spells.
    Handle(u32),
}

/// The operands of the `a != b` a reader writes, where `xor(compared, negation)` is one: `a != b` elaborates to `Bool/not(a == b)`, which is `xor(a == b, true)`, so `compared` is an equality the table writes `==` and `negation` the literal `true`.
fn negated_equality<T: IntrinsicOperand>(compared: &T, negation: &T) -> Option<(T, T)> {
    if !matches!(negation.as_intrinsic(), Some(Intrinsic::Bool(true))) {
        return None;
    }
    // An equality holds no proof, so whether its reader states one is never asked.
    let states: fn(&T) -> bool = |_| false;
    match intrinsic_form(compared.as_intrinsic()?.clone(), states) {
        IntrinsicForm::Infix(InfixOp::Eql, left, right) => Some((left, right)),
        _ => None,
    }
}

/// The absolute path a reader writes an intrinsic's `path` by: an operation at its own path, and a carrier's type at the root, where `/sys` hoists it — `/sys/Bool`.
pub fn intrinsic_path(sys: &str, path: &str) -> Qualifier {
    Qualifier::from(iter::once(sys).chain(path.split('/')))
}

/// The segments below `/sys` of the declaration an intrinsic's `path` names: a carrier's type `X` at `X/X`, below the carrier `/sys` hoists to its root, and an operation at its own path.
fn declared_below(path: &str) -> Vec<&str> {
    let mut segments = path.split('/').collect::<Vec<_>>();
    if let [carrier] = segments[..] {
        segments.push(carrier);
    }

    segments
}

/// The declaration under `/sys` an intrinsic's `path` names, `sys` being the word the registry's roots mount it at (`RootSyntax::sys`): a carrier's type `X` at `X/X`, an operation at its own path.
pub fn intrinsic_global(sys: &str, path: &str) -> Global {
    Global::Authored(Qualifier::from(iter::once(sys).chain(declared_below(path))))
}

/// The declaration under `/sys` that forms the carrier `head` keys on, `/sys/Nat/Nat` for `Nat`, `sys` being the word `/sys` is mounted at, read off the path its former is written at. None for a head no intrinsic former keys: a nominal one, or a tuple's shape.
pub fn carrier_former(sys: &str, head: &HeadKey) -> Option<Global> {
    let former = match head {
        HeadKey::Nat => Intrinsic::NatType,
        HeadKey::Byte => Intrinsic::ByteType,
        HeadKey::Int => Intrinsic::IntType,
        HeadKey::Flt => Intrinsic::FltType,
        HeadKey::Bool => Intrinsic::BoolType,
        HeadKey::Bytes => Intrinsic::BytesType,
        HeadKey::Handle => Intrinsic::HandleType,
        HeadKey::List => Intrinsic::ListType(Term::type_ground()),
        HeadKey::Latch => Intrinsic::LatchType,
        HeadKey::Box => Intrinsic::BoxType(Term::type_ground()),
        HeadKey::Io => Intrinsic::IoType(Term::type_ground()),
        HeadKey::Nominal(_) | HeadKey::TupleType(_) => return None,
    };

    match intrinsic_form(former, |_| false) {
        IntrinsicForm::Named(path) => Some(intrinsic_global(sys, path)),
        IntrinsicForm::Call { path, .. } => Some(intrinsic_global(sys, &path)),
        _ => None,
    }
}

/// The intrinsic type former `/sys` declares at `global`, over `operands`: `NatType` at `/sys/Nat/Nat` over none, `ListType(T)` at `/sys/List/List` over `T`, `sys` being the word the registry's roots mount `/sys` at (`RootSyntax::sys`). `None` where `global` names no intrinsic former, or `operands` are not as many as it takes. What a former written by its name and applied in full is, read off the path each former is written at ([`intrinsic_form`]) once for the process, below the root, so the table holds nothing a registry decides: elaboration asks it of every name it meets, which is why it is handed the root's word and not the registry it would copy out of a context.
pub fn intrinsic_former<T: Clone>(
    sys: &str,
    global: &Global,
    operands: &[T],
) -> Option<Intrinsic<T>> {
    static FORMERS: OnceLock<HashMap<Vec<String>, IntrinsicFormer>> = OnceLock::new();

    let Global::Authored(name) = global else {
        return None;
    };
    let (root, below) = name.segments().split_first()?;
    if root != sys {
        return None;
    }

    FORMERS
        .get_or_init(|| {
            let closed: [fn() -> Intrinsic; 8] = [
                || Intrinsic::BoolType,
                || Intrinsic::NatType,
                || Intrinsic::ByteType,
                || Intrinsic::IntType,
                || Intrinsic::FltType,
                || Intrinsic::BytesType,
                || Intrinsic::HandleType,
                || Intrinsic::LatchType,
            ];
            let over_one: [fn(Term) -> Intrinsic; 3] =
                [Intrinsic::ListType, Intrinsic::BoxType, Intrinsic::IoType];

            closed
                .map(IntrinsicFormer::Closed)
                .into_iter()
                .chain(over_one.map(IntrinsicFormer::OverOne))
                .map(|former| {
                    let spelled = match former {
                        IntrinsicFormer::Closed(former) => former(),
                        IntrinsicFormer::OverOne(former) => former(Term::type_ground()),
                    };
                    let path = match intrinsic_form(spelled, |_| false) {
                        IntrinsicForm::Named(path) => path.to_owned(),
                        IntrinsicForm::Call { path, .. } => path,
                        _ => unreachable!("a type former is written by its name"),
                    };
                    let below = declared_below(&path)
                        .into_iter()
                        .map(str::to_string)
                        .collect();
                    (below, former)
                })
                .collect()
        })
        .get(below)?
        .over(operands)
}

/// An intrinsic type former as [`intrinsic_former`] builds it: closed, or over its one operand. Each is its constructor, so the table kept for the process holds no term.
#[derive(Clone, Copy)]
enum IntrinsicFormer {
    Closed(fn() -> Intrinsic),
    OverOne(fn(Term) -> Intrinsic),
}

impl IntrinsicFormer {
    /// The former over `operands`, of whichever term: its constructor's node with each operand put where the constructor's own stands.
    fn over<T: Clone>(self, operands: &[T]) -> Option<Intrinsic<T>> {
        match (self, operands) {
            (IntrinsicFormer::Closed(former), []) => {
                Some(former().map(|_| unreachable!("a closed former holds no operand")))
            }
            (IntrinsicFormer::OverOne(former), [operand]) => {
                Some(former(Term::type_ground()).map(|_| operand.clone()))
            }
            _ => None,
        }
    }
}

/// How `intrinsic` is written: see [`IntrinsicForm`]. `states` answers, of the proof an operation holds of its bound, whether its reader must write it (axis (i)): the operation is then its call with the proof ([`IntrinsicForm::Proved`]), and otherwise the call or the operator that leaves the proof to elaboration.
pub fn intrinsic_form<T: IntrinsicOperand>(
    intrinsic: Intrinsic<T>,
    states: impl Fn(&T) -> bool,
) -> IntrinsicForm<T> {
    operated_form(intrinsic, states, true)
}

/// How `intrinsic` is written where no operator stands for it: [`intrinsic_form`], an operation it writes by an operator the call of its function instead. A successor over a symbolic tail is written as the sum it is, which no call of this table's holds ([`IntrinsicForm::NatAbove`]).
pub fn intrinsic_call<T: IntrinsicOperand>(
    intrinsic: Intrinsic<T>,
    states: impl Fn(&T) -> bool,
) -> IntrinsicForm<T> {
    operated_form(intrinsic, states, false)
}

/// The table both readings of an intrinsic are read from, `operators` answering whether an operation that has an operator is written by it.
fn operated_form<T: IntrinsicOperand>(
    intrinsic: Intrinsic<T>,
    states: impl Fn(&T) -> bool,
    operators: bool,
) -> IntrinsicForm<T> {
    // An operation of two operands by its operator, or by its function at `path`.
    let operated = |symbol: &str, path: &str, left: T, right: T| match operators {
        true => IntrinsicForm::Infix(
            InfixOp::from_symbol(symbol).expect("an operator's symbol"),
            left,
            right,
        ),
        false => IntrinsicForm::Call {
            path: path.into(),
            implicits: vec![],
            explicits: vec![left, right],
        },
    };
    // An operation that holds the proof of its bound, as its call: with the proof where its reader must write it, and as any other call where they need not.
    let bounded = |path: &str, implicits: Vec<T>, explicits: Vec<T>, proof: T| match states(&proof)
    {
        true => IntrinsicForm::Proved {
            path: path.into(),
            implicits,
            explicits,
            proof,
        },
        false => IntrinsicForm::Call {
            path: path.into(),
            implicits,
            explicits,
        },
    };

    match intrinsic {
        Intrinsic::BoolType => IntrinsicForm::Named("Bool"),
        Intrinsic::Bool(value) => IntrinsicForm::Bool(value),
        Intrinsic::BoolAnd(l, r) => operated("&&", "Bool/and", l, r),
        Intrinsic::BoolOr(l, r) => operated("||", "Bool/or", l, r),
        Intrinsic::BoolXor(l, r) => match negated_equality(&l, &r).filter(|_| operators) {
            Some((left, right)) => IntrinsicForm::Infix(InfixOp::Neq, left, right),
            None => IntrinsicForm::Call {
                path: "Bool/xor".into(),
                implicits: vec![],
                explicits: vec![l, r],
            },
        },
        Intrinsic::BoolEql(l, r) => operated("==", "Bool/eql", l, r),
        Intrinsic::NatType => IntrinsicForm::Named("Nat"),
        Intrinsic::Nat(Nat::Zero) => IntrinsicForm::Nat(Natural::zero()),
        // A successor over `0` is a plain numeral; over a symbolic tail it is that tail plus its literal floor.
        Intrinsic::Nat(Nat::Succ(floor, tail)) => {
            match matches!(tail.as_intrinsic(), Some(Intrinsic::Nat(Nat::Zero))) {
                true => IntrinsicForm::Nat(floor),
                false => IntrinsicForm::NatAbove { tail, floor },
            }
        }
        Intrinsic::NatEql(l, r) => operated("==", "Nat/eql", l, r),
        Intrinsic::NatAdd(l, r) => operated("+", "Nat/add", l, r),
        Intrinsic::NatSub(l, r) => operated("-", "Nat/sub", l, r),
        Intrinsic::NatMul(l, r) => operated("*", "Nat/mul", l, r),
        Intrinsic::NatDiv {
            dividend: l,
            divisor: r,
            non_zero,
        } => match states(&non_zero) {
            true => bounded("Nat/div", vec![], vec![l, r], non_zero),
            false => operated("/", "Nat/div", l, r),
        },
        Intrinsic::NatRem {
            dividend: l,
            divisor: r,
            non_zero,
        } => match states(&non_zero) {
            true => bounded("Nat/rem", vec![], vec![l, r], non_zero),
            false => operated("%", "Nat/rem", l, r),
        },
        Intrinsic::NatLe(l, r) => match successor_of(&l).filter(|_| operators) {
            Some(below) => IntrinsicForm::Infix(InfixOp::Lt, below, r),
            None => operated("<=", "Nat/le", l, r),
        },
        Intrinsic::NatAnd(l, r) => IntrinsicForm::Call {
            path: "Nat/and".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatOr(l, r) => IntrinsicForm::Call {
            path: "Nat/or".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatXor(l, r) => IntrinsicForm::Call {
            path: "Nat/xor".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatMin(l, r) => IntrinsicForm::Call {
            path: "Nat/min".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatMax(l, r) => IntrinsicForm::Call {
            path: "Nat/max".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatShl(l, r) => IntrinsicForm::Call {
            path: "Nat/shl".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatPow(l, r) => IntrinsicForm::Call {
            path: "Nat/pow".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::NatShr(l, r) => IntrinsicForm::Call {
            path: "Nat/shr".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::ByteType => IntrinsicForm::Named("Byte"),
        Intrinsic::Byte(value) => IntrinsicForm::Byte(value),
        Intrinsic::ByteToNat(i) => IntrinsicForm::Call {
            path: "Byte/to_nat".into(),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::ByteBelow(i) => IntrinsicForm::Call {
            path: "Byte/below".into(),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::NatToByte { nat, below } => bounded("Byte/of_nat", vec![], vec![nat], below),
        Intrinsic::IntType => IntrinsicForm::Named("Int"),
        Intrinsic::Int(value) => IntrinsicForm::Int(value),
        Intrinsic::IntEql(l, r) => operated("==", "Int/eql", l, r),
        Intrinsic::IntAdd(l, r) => operated("+", "Int/add", l, r),
        Intrinsic::IntSub(l, r) => operated("-", "Int/sub", l, r),
        Intrinsic::IntMul(l, r) => operated("*", "Int/mul", l, r),
        Intrinsic::IntDiv {
            dividend: l,
            divisor: r,
            non_zero,
        } => match states(&non_zero) {
            true => bounded("Int/div", vec![], vec![l, r], non_zero),
            false => operated("/", "Int/div", l, r),
        },
        // A natural, which `%` at `Int` widens: the operator spells the widening, and the remainder alone its `/sys` function.
        Intrinsic::IntRem {
            dividend: l,
            divisor: r,
            non_zero,
        } => bounded("Int/rem", vec![], vec![l, r], non_zero),
        Intrinsic::IntLe(l, r) => match successor_of(&l).filter(|_| operators) {
            Some(below) => IntrinsicForm::Infix(InfixOp::Lt, below, r),
            None => operated("<=", "Int/le", l, r),
        },
        Intrinsic::IntAnd(l, r) => IntrinsicForm::Call {
            path: "Int/and".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::IntOr(l, r) => IntrinsicForm::Call {
            path: "Int/or".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::IntXor(l, r) => IntrinsicForm::Call {
            path: "Int/xor".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::IntMin(l, r) => IntrinsicForm::Call {
            path: "Int/min".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::IntMax(l, r) => IntrinsicForm::Call {
            path: "Int/max".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::IntShl(l, r) => IntrinsicForm::Call {
            path: "Int/shl".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::IntShr(l, r) => IntrinsicForm::Call {
            path: "Int/shr".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltType => IntrinsicForm::Named("Flt"),
        Intrinsic::Flt(flt) => IntrinsicForm::Flt(flt),
        Intrinsic::FltAdd(Rounding::TiesToEven, l, r) => operated("+", "Flt/add", l, r),
        Intrinsic::FltSub(Rounding::TiesToEven, l, r) => operated("-", "Flt/sub", l, r),
        Intrinsic::FltMul(Rounding::TiesToEven, l, r) => operated("*", "Flt/mul", l, r),
        Intrinsic::FltDiv(Rounding::TiesToEven, l, r) => operated("/", "Flt/div", l, r),
        Intrinsic::FltAdd(rounding, l, r) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "add"),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltSub(rounding, l, r) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "sub"),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltMul(rounding, l, r) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "mul"),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltDiv(rounding, l, r) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "div"),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltFma(rounding, a, b, c) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "fma"),
            implicits: vec![],
            explicits: vec![a, b, c],
        },
        Intrinsic::FltRem(l, r) => operated("%", "Flt/rem", l, r),
        Intrinsic::FltEql(l, r) => operated("==", "Flt/eql", l, r),
        Intrinsic::FltLt(l, r) => operated("<", "Flt/lt", l, r),
        Intrinsic::FltLe(l, r) => operated("<=", "Flt/le", l, r),
        Intrinsic::FltMin(l, r) => IntrinsicForm::Call {
            path: "Flt/min".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltMax(l, r) => IntrinsicForm::Call {
            path: "Flt/max".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltCopysign(l, r) => IntrinsicForm::Call {
            path: "Flt/copysign".into(),
            implicits: vec![],
            explicits: vec![l, r],
        },
        Intrinsic::FltNeg(i) => IntrinsicForm::Call {
            path: "Flt/neg".into(),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::FltAbs(i) => IntrinsicForm::Call {
            path: "Flt/abs".into(),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::FltSqrt(rounding, i) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "sqrt"),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::FltRoundIntegral(rounding, i) => IntrinsicForm::Call {
            path: format!("Flt/{}", rounding.integral_label()),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::FltToLeBytes(i) => IntrinsicForm::Call {
            path: "Flt/to_le_bytes".into(),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::FltOfLeBytes {
            bytes: i,
            eight_bytes,
        } => bounded("Flt/of_le_bytes", vec![], vec![i], eight_bytes),
        // `%` at `Int` is the widening of Euclid's remainder, a natural, and is written as the operator where the remainder's proof is left to elaboration: where its reader must write the proof, the widening is a call over the remainder's.
        Intrinsic::NatToInt(i) => match i.as_intrinsic() {
            Some(Intrinsic::IntRem {
                dividend,
                divisor,
                non_zero,
            }) if operators && !states(non_zero) => {
                IntrinsicForm::Infix(InfixOp::Rem, dividend.clone(), divisor.clone())
            }
            _ => IntrinsicForm::Call {
                path: "Int/of_nat".into(),
                implicits: vec![],
                explicits: vec![i],
            },
        },
        Intrinsic::IntAbs(i) => IntrinsicForm::Call {
            path: "Int/abs".into(),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::NatToFlt(rounding, i) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "of_nat"),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::IntToNat { int: i, non_neg } => bounded("Int/to_nat", vec![], vec![i], non_neg),
        Intrinsic::IntToFlt(rounding, i) => IntrinsicForm::Call {
            path: flt_rounded(rounding, "of_int"),
            implicits: vec![],
            explicits: vec![i],
        },
        Intrinsic::FltToNat { flt: i, non_neg } => bounded("Flt/to_nat", vec![], vec![i], non_neg),
        Intrinsic::FltToInt { flt: i, finite } => bounded("Flt/to_int", vec![], vec![i], finite),
        Intrinsic::FltMantissa { flt: i, finite } => {
            bounded("Flt/mantissa", vec![], vec![i], finite)
        }
        Intrinsic::FltExponent { flt: i, finite } => {
            bounded("Flt/exponent", vec![], vec![i], finite)
        }
        Intrinsic::BytesType => IntrinsicForm::Named("Bytes"),
        Intrinsic::Bytes(bytes) => IntrinsicForm::Bytes(packed_atoms(&bytes)),
        Intrinsic::BytesLen(b) => IntrinsicForm::Call {
            path: "Bytes/length".into(),
            implicits: vec![],
            explicits: vec![b],
        },
        Intrinsic::BytesEql(l, r) => operated("==", "Bytes/eql", l, r),
        Intrinsic::BytesGet {
            bytes: b,
            index: i,
            in_range,
        } => bounded("Bytes/get", vec![], vec![b, i], in_range),
        Intrinsic::BytesSlice {
            bytes,
            start,
            length,
            within,
        } => bounded("Bytes/slice", vec![], vec![bytes, start, length], within),
        // An append has no named form in the surface: `0x[..acc, b]` is how a program writes one, and so how a report does.
        Intrinsic::BytesAppend { bytes, element } => {
            // An atom appended to a run whose atoms are all written is that run and the atom, `0x[b]` over the empty one; to any other value, that value spread before it.
            let mut entries =
                packed_run(&bytes).unwrap_or_else(|| vec![LiteralEntry::Spread(bytes)]);
            entries.push(LiteralEntry::Item(element));
            IntrinsicForm::Bytes(entries)
        }
        Intrinsic::BytesConcat { operands } => {
            let mut entries = Vec::new();
            packed_entries(operands, &mut entries);
            IntrinsicForm::Bytes(entries)
        }
        // The bound is dropped like every other proof operand — it is not what the program wrote.
        Intrinsic::BytesReplicate { count, atom } => IntrinsicForm::Call {
            path: "Bytes/replicate".into(),
            implicits: vec![],
            explicits: vec![count, atom],
        },
        Intrinsic::BytesAnd {
            left,
            right,
            same_length,
        } => bounded("Bytes/and", vec![], vec![left, right], same_length),
        Intrinsic::BytesOr {
            left,
            right,
            same_length,
        } => bounded("Bytes/or", vec![], vec![left, right], same_length),
        Intrinsic::BytesXor {
            left,
            right,
            same_length,
        } => bounded("Bytes/xor", vec![], vec![left, right], same_length),
        // A parameterized type former is applied as its `/sys` global is, `List(Nat)` and never `List Nat`: the same type reaches a report as the intrinsic node and as that global applied, and a reader shown the two spelled apart is told two types where there is one.
        Intrinsic::ListType(elem) => IntrinsicForm::Call {
            path: "List".into(),
            implicits: vec![],
            explicits: vec![elem],
        },
        Intrinsic::List {
            element: _,
            items: elems,
        } => IntrinsicForm::List(elems.into_iter().map(LiteralEntry::Item).collect()),
        Intrinsic::ListLen { element: ty, list } => IntrinsicForm::Call {
            path: "List/length".into(),
            implicits: vec![ty],
            explicits: vec![list],
        },
        Intrinsic::ListGet {
            element: ty,
            list,
            index,
            in_range,
        } => bounded("List/get", vec![ty], vec![list, index], in_range),
        Intrinsic::ListSlice {
            element: ty,
            list,
            start,
            length,
            within,
        } => bounded("List/slice", vec![ty], vec![list, start, length], within),
        Intrinsic::ListSet {
            element: ty,
            list,
            index,
            item,
            in_range,
        } => bounded("List/set", vec![ty], vec![list, index, item], in_range),
        Intrinsic::ListAppend {
            element: _,
            list,
            item,
        } => {
            let mut entries = list_run(&list).unwrap_or_else(|| vec![LiteralEntry::Spread(list)]);
            entries.push(LiteralEntry::Item(item));
            IntrinsicForm::List(entries)
        }
        Intrinsic::ListConcat {
            element: _,
            operands,
        } => {
            let mut entries = Vec::new();
            list_entries(operands, &mut entries);
            IntrinsicForm::List(entries)
        }
        Intrinsic::ListMap {
            from: a,
            to: b,
            list,
            function: f,
        } => IntrinsicForm::Call {
            path: "List/map".into(),
            implicits: vec![a, b],
            explicits: vec![list, f],
        },
        Intrinsic::ListFold {
            element,
            result,
            list,
            init,
            function,
        } => IntrinsicForm::Call {
            path: "List/fold".into(),
            implicits: vec![element, result],
            explicits: vec![list, init, function],
        },
        Intrinsic::HandleType => IntrinsicForm::Named("Handle"),
        // The three `/sys/Handle` constants are the only handles a term ever holds: every other handle is minted by the host at run time, behind an `Io` no reduction enters. The last arm names a token no source can spell, and spells the token rather than abort the diagnostic it is inside.
        Intrinsic::Handle(StdioCodes::STDIN) => IntrinsicForm::Named("Handle/stdin"),
        Intrinsic::Handle(StdioCodes::STDOUT) => IntrinsicForm::Named("Handle/stdout"),
        Intrinsic::Handle(StdioCodes::STDERR) => IntrinsicForm::Named("Handle/stderr"),
        Intrinsic::Handle(token) => IntrinsicForm::Handle(token),
        Intrinsic::LatchType => IntrinsicForm::Named("Io/Latch"),
        Intrinsic::BoxType(elem) => IntrinsicForm::Call {
            path: "Box".into(),
            implicits: vec![],
            explicits: vec![elem],
        },
        Intrinsic::Latch => IntrinsicForm::Call {
            path: "Io/Latch/new".into(),
            implicits: vec![],
            explicits: vec![],
        },
        Intrinsic::LatchTrip { latch } => IntrinsicForm::Call {
            path: "Io/Latch/trip".into(),
            implicits: vec![],
            explicits: vec![latch],
        },
        Intrinsic::LatchTripped { latch } => IntrinsicForm::Call {
            path: "Io/Latch/tripped".into(),
            implicits: vec![],
            explicits: vec![latch],
        },
        Intrinsic::Box { element, value } => IntrinsicForm::Call {
            path: "Box/new".into(),
            implicits: vec![element],
            explicits: vec![value],
        },
        Intrinsic::BoxGet { element, target } => IntrinsicForm::Call {
            path: "Box/get".into(),
            implicits: vec![element],
            explicits: vec![target],
        },
        Intrinsic::BoxSet {
            element,
            target,
            value,
        } => IntrinsicForm::Call {
            path: "Box/set".into(),
            implicits: vec![element],
            explicits: vec![target, value],
        },
        Intrinsic::IoType(result) => IntrinsicForm::Call {
            path: "Io".into(),
            implicits: vec![],
            explicits: vec![result],
        },
        Intrinsic::IoPure {
            result: type_,
            value,
        } => IntrinsicForm::Call {
            path: "Io/pure".into(),
            implicits: vec![type_],
            explicits: vec![value],
        },
        Intrinsic::IoBind {
            from: a,
            to: b,
            action,
            continuation: f,
        } => IntrinsicForm::Call {
            path: "Io/bind".into(),
            implicits: vec![a, b],
            explicits: vec![action, f],
        },
        Intrinsic::IoSuspend {
            result,
            on,
            tripped,
            cancel,
            rest,
        } => IntrinsicForm::Call {
            path: "Io/suspend".into(),
            implicits: vec![result],
            explicits: vec![on, tripped, cancel, rest],
        },
        Intrinsic::IoAdvance {
            from,
            to,
            action,
            done,
            suspended,
        } => IntrinsicForm::Call {
            path: "Io/advance".into(),
            implicits: vec![from, to],
            explicits: vec![action, done, suspended],
        },
    }
}

/// What `left` is the successor of, where `left <= right` is the `a < b` a reader writes: `<` at `Nat` and `Int` is the `<=` of its left side's successor (`/std/Nat/lt`, `/std/Int/lt`), written `a + 1` — at `Nat` a successor over a symbolic tail, or a sum with the literal `1` at either carrier. A literal, `1 <= b`, and a sum past the successor, `a + 2 <= b`, are the comparisons they are.
fn successor_of<T: IntrinsicOperand>(left: &T) -> Option<T> {
    match left.as_intrinsic()? {
        Intrinsic::Nat(Nat::Succ(floor, tail)) if *floor == Natural::from(1u32) => {
            (!matches!(tail.as_intrinsic(), Some(Intrinsic::Nat(Nat::Zero)))).then(|| tail.clone())
        }
        Intrinsic::NatAdd(below, step) | Intrinsic::IntAdd(below, step) => {
            is_literal_one(step).then(|| below.clone())
        }
        _ => None,
    }
}

/// Whether `term` is the literal `1` of `Nat` or of `Int`, the step of a successor written as a sum ([`successor_of`]).
pub fn is_literal_one<T: IntrinsicOperand>(term: &T) -> bool {
    match term.as_intrinsic() {
        Some(Intrinsic::Nat(Nat::Succ(floor, tail))) => {
            *floor == Natural::from(1u32)
                && matches!(tail.as_intrinsic(), Some(Intrinsic::Nat(Nat::Zero)))
        }
        Some(Intrinsic::Int(value)) => *value == Integer::from(1i32),
        _ => false,
    }
}

fn print_core<T: Printable>(term: T, spelling: &Rc<Spelling>) -> Printer {
    print_minting(term, spelling, &Minting::default())
}

/// [`print_core`] under `mint`: a fresh one for a render, a recording one for [`build_rename`]'s dry run — which is allowed what the render is, so the two elide at the same subterms and open the same binders in the same order.
///
/// Written whole, a render builds Curios/Core's own tree, and its dry run the shown tree, which alone holds a binder's label before the rename the dry run is for.
fn print_minting<T: Printable>(term: T, spelling: &Rc<Spelling>, mint: &Minting) -> Printer {
    if spelling.writes_whole() && mint.recorded.is_none() {
        mint.allow(&term);
        return print_core_term(
            core_written(term, Frame::<CoreText>::new(spelling, mint)),
            spelling.sys,
        );
    }
    // The translation is tried on a mint of its own, taken up where it prints the term: one it declines is printed here as it would have been untranslated. It reads a lowered term, which a Core term is embedded as.
    if spelling.translated {
        let lowered = term.lowered();
        let attempt = mint.attempt(&lowered);
        if let Some(printed) = from_core(&lowered, spelling, &attempt)
            .map(|term| print_term(term, FlatMatch::DEFAULT, spelling.sys))
        {
            mint.adopt(attempt);
            return printed;
        }
        spelling.declined.set(true);
    }

    mint.allow(&term);
    print_shown(
        core_written(term, Frame::new(spelling, mint)),
        shown_options(spelling),
        spelling.sys,
    )
}

/// What a render under `spelling` tells the printer of a shown term: a decorator above its operand where the two do not fit their line where Curios/Core is written as a text of its own, and beside it where a sentence quotes one.
fn shown_options(spelling: &Spelling) -> ShownOptions {
    ShownOptions {
        decorators_above: spelling.writes_as_text(),
    }
}

/// `term` as the shown tree a render under `spelling` builds, on a mint of its own.
fn written_term<T: Printable, D: Rendered>(term: T, spelling: &Rc<Spelling>) -> crate::Term<D> {
    let mint = Minting::default();
    mint.allow(&term);

    core_written(term, Frame::new(spelling, &mint))
}

/// A value of Core a report or a dump writes, under a spelling or faithfully.
pub trait Spellable: Sized {
    /// This value paired with the [`Spelling`] it renders under — the parameter `Display::fmt` cannot take. See the axes documented above.
    fn spelled<'a>(&'a self, spelling: &Rc<Spelling>) -> Spelled<'a, Self> {
        Spelled::new(self, spelling)
    }
}

/// What holds a term, rendered faithfully: core's own names, every universe shown, and every intrinsic under the root `syntax` mounts `/sys` at, which is why it takes the registry.
pub trait Faithful: Spellable {
    /// This value under the faithful spelling `syntax` makes ([`Spelling::new`]).
    fn faithful(&self, syntax: &SyntaxRegistry) -> Spelled<'_, Self> {
        Spelled::new(self, &Rc::new(Spelling::new(syntax)))
    }
}

/// What holds no term — a level, a universe error — rendered faithfully: as core holds it, every universe shown, with no spelling made, since nothing in it is a name or an intrinsic a spelling decides.
pub trait FaithfulUniverse {
    /// This value as core holds it.
    fn faithful(&self) -> String;
}

impl Spellable for Term {}

impl Faithful for Term {}

impl Spellable for Lowered {}

impl Spellable for Level {}

impl FaithfulUniverse for Level {
    fn faithful(&self) -> String {
        reader_level(self)
    }
}

impl Spellable for WitnessKey {}

impl Spellable for UniverseError {}

impl FaithfulUniverse for UniverseError {
    fn faithful(&self) -> String {
        universe_error_written(self, reader_level)
    }
}

impl<T: Printable> Spellable for Definitions<T> {}

/// A module's dump is Curios/Core proper.
impl Faithful for Definitions {
    fn faithful(&self, syntax: &SyntaxRegistry) -> Spelled<'_, Self> {
        Spelled::new(self, &Rc::new(Spelling::core_text(syntax)))
    }
}

impl<T: Printable> Spellable for Program<T> {}

/// A program's dump is spelled as its module's is.
impl Faithful for Program {
    fn faithful(&self, syntax: &SyntaxRegistry) -> Spelled<'_, Self> {
        Spelled::new(self, &Rc::new(Spelling::core_text(syntax)))
    }
}

/// A term a print writes, Core's or the lowered one, under its spelling.
impl<T: Printable> fmt::Display for Spelled<'_, T> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.spelling().begun();
        let spelling = self.spelling().with_words(self.value());
        let printer = print_core(self.value().clone(), &spelling);
        match self.width() {
            // The width is a target, not a guarantee: content with no break point still overruns.
            Some(width) => run_printer_within(printer, formatter, 4, width),
            None => run_printer(printer, formatter, 4),
        }
    }
}

impl fmt::Display for Spelled<'_, Level> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&level_spelled(self.value(), self.spelling()))
    }
}

/// A key as a reader sees it: each nominal head spelled as the report's reader reaches it. A key is core's identity for a witness — the thing the registry is indexed by — so its own `Display` is faithful, and only a report has a reader to spell it for.
impl fmt::Display for Spelled<'_, WitnessKey> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let head = |head: &HeadKey| match head {
            HeadKey::Nominal(name) => self.spelling().symbol(name),
            head => head.to_string(),
        };
        match self.value().heads() {
            [single] => formatter.write_str(&head(single)),
            heads => {
                let heads = heads.iter().map(head).collect::<Vec<_>>();

                write!(formatter, "({})", heads.join(", "))
            }
        }
    }
}

impl fmt::Display for Spelled<'_, UniverseError> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&universe_error_written(self.value(), |level| {
            level_spelled(level, self.spelling())
        }))
    }
}

/// What `error` says, each level in it written by `level`: a spelling's, or core's own where the error is written faithfully ([`FaithfulUniverse`]).
fn universe_error_written(error: &UniverseError, level: impl Fn(&Level) -> String) -> String {
    match error {
        UniverseError::OffsetOverflow => "universe level offset overflow".to_string(),
        UniverseError::EscapingLevel => {
            "a universe metavariable or parameter escaped its scope".to_string()
        }
        UniverseError::EscapingQuality => {
            "a sort parameter escaped the instance it is read at".to_string()
        }
        UniverseError::InstanceArity { expected, got } => {
            format!("universe instance has {got} arguments but its scheme expects {expected}")
        }
        UniverseError::QualityArity { expected, got } => format!(
            "universe instance states {got} sorts but its scheme leaves {expected} to its caller"
        ),
        UniverseError::UnknownMeta(meta) => format!("unknown universe meta {meta}"),
        UniverseError::MismatchedRecursiveContexts => {
            "members of one recursive group carry different universe contexts".to_string()
        }
        // The elaborator words a conflict for its reader itself (`curios-elab`'s `Error::UniverseInconsistency`), from the reasons on its path: this is the inequality alone.
        UniverseError::Inconsistency { lower, upper, path } => format!(
            "this {} would need to be strictly below itself ({} ≤ {})",
            inconsistent_sort(path),
            level(lower),
            level(upper),
        ),
    }
}

impl<T: Printable> fmt::Display for Spelled<'_, Definitions<T>> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.spelling().begun();
        let items = print_items(self.value(), formatter, self.spelling())?;
        if items > 0 {
            writeln!(formatter)?;
        }

        Ok(())
    }
}

/// The module's items, then the entry, with the type it states beneath it.
impl<T: Printable> fmt::Display for Spelled<'_, Program<T>> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (program, spelling) = (self.value(), self.spelling());
        spelling.begun();
        if print_items(&program.definitions, formatter, spelling)? > 0 {
            formatter.write_str("\n\n")?;
        }
        let printer = match spelling.writes_whole() {
            true => print_core_entry(
                entry_written(program, spelling),
                FlatMatch::DEFAULT,
                spelling.sys,
            ),
            false => print_shown_entry(
                entry_written(program, spelling),
                shown_options(spelling),
                spelling.sys,
            ),
        };

        write_printer(printer, formatter, spelling)
    }
}

/// The term a program closes with and the type it states, as `spelling` writes them.
fn entry_written<T: Printable, D: Rendered>(
    program: &Program<T>,
    spelling: &Rc<Spelling>,
) -> CoreEntry<D> {
    let written = |term: &T| written_term(term.clone(), &spelling.with_words(term));

    CoreEntry {
        body: written(&program.entrypoint.body),
        type_: program.entrypoint.type_.as_ref().map(written),
    }
}

impl Spelled<'_, Definitions> {
    /// The tree of Curios/Core these definitions are written whole as, which [`to_core`](crate::to_core) reads with no parse between: the print is the reader's inverse by its type, since the tree holds no form the reader does not read.
    pub fn written(&self) -> CoreFile {
        let spelling = Rc::new((**self.spelling()).clone().written_whole());
        spelling.begun();
        let mut items = Vec::new();
        items_written(self.value(), &spelling, |item| {
            items.push(item);
            Ok(())
        })
        .expect("collecting an item does not fail");

        CoreFile { items, entry: None }
    }
}

/// `printer` run against `formatter` at the width `spelling` lays its groups out against, or at none.
fn write_printer(
    printer: Printer,
    formatter: &mut fmt::Formatter<'_>,
    spelling: &Spelling,
) -> fmt::Result {
    match spelling.width() {
        Some(width) => run_printer_within(printer, formatter, 4, width),
        None => run_printer(printer, formatter, 4),
    }
}

/// A crate below this one writes Core through a spelling it is handed: a term as [`Spelled`] writes it, a level as a dump does.
impl Notation for Spelling {
    fn term(&self, term: &Term) -> String {
        term.spelled(&Rc::new(self.clone())).to_string()
    }

    fn level(&self, level: &Level) -> String {
        level_spelled(level, self)
    }
}

/// The items, one per declaration, each as Curios/Core declares it and a blank line apart, answering how many it wrote — built and printed one item at a time by *iterating* the flat items (never re-folding into a nested term), so `wonder --stage core` stays O(N) and never builds the nested term a deep module overflows on. A definition a `foreign` row implies is written nowhere where it is the one the row makes, which a reader makes again where it reads the row.
fn print_items<T: Printable>(
    definitions: &Definitions<T>,
    formatter: &mut fmt::Formatter<'_>,
    spelling: &Rc<Spelling>,
) -> Result<usize, fmt::Error> {
    let mut written = 0;
    let mut write = |formatter: &mut fmt::Formatter<'_>, printer: Printer| {
        if written > 0 {
            formatter.write_str("\n\n")?;
        }
        written += 1;

        write_printer(printer, formatter, spelling)
    };
    match spelling.writes_whole() {
        true => items_written::<T, CoreText>(definitions, spelling, |item| {
            write(
                formatter,
                print_core_item(item, FlatMatch::DEFAULT, spelling.sys),
            )
        })?,
        false => items_written::<T, Shown>(definitions, spelling, |item| {
            write(
                formatter,
                print_shown_item(item, shown_options(spelling), spelling.sys),
            )
        })?,
    }

    Ok(written)
}

/// Each item of `definitions` as `spelling` writes it, in a tree of the dialect `D`, handed to `each` as it is built.
fn items_written<T: Printable, D: Rendered>(
    definitions: &Definitions<T>,
    spelling: &Rc<Spelling>,
    mut each: impl FnMut(CoreItem<D>) -> fmt::Result,
) -> fmt::Result {
    let written = |item: &Item<T>| match &spelling.only {
        Some(only) => item.declared_names().iter().any(|name| only.contains(name)),
        None => true,
    };
    for item in definitions.items.iter().filter(|item| written(item)) {
        match item {
            Item::Let(definition) => {
                // A foreign row is stated by its form, which implies the definition that calls it: one written beside it where it is not that one.
                if let Some(function) = foreign_row(definition) {
                    let made = spelling.form_scope.as_ref().map(|scope| {
                        Definition::foreign(definition.name, Arc::clone(&function), &scope.syntax)
                    });
                    let implied = made.is_some_and(|made| **definition == held_as(&made));
                    each(CoreItem::Foreign(foreign_declared(
                        definition, &function, spelling,
                    )))?;
                    if implied {
                        continue;
                    }
                }
                if let Some(test) = test_declared(definition, spelling) {
                    each(CoreItem::Test(test))?;
                    continue;
                }
                let member = Member {
                    definition,
                    proof: definition.proof,
                    value_sort: definition.value_sort.as_ref(),
                    universe_context: Some(&definition.universe_context),
                    group: None,
                };
                each(CoreItem::Lets(vec![member.written(spelling)]))?;
            }
            Item::Rec(rec) => {
                let mut context = Some(rec.universe_context());
                // Each member's scopes opened at a local of its own, past every identity a module holds, so what the group binds is told from an instance of a member.
                let locals = (0..rec.exports().len())
                    .map(|index| Free::local(GROUPED + index as u64, None))
                    .collect::<Vec<_>>();
                let definitions = rec.opened(&locals.iter().map(T::free_var).collect::<Vec<_>>());
                let universes = rec.universe_context().identity_instance();
                let spelling = &Rc::new(spelling.grouping(locals.iter().copied().zip(
                    rec.exports().iter().map(|export| Instance {
                        name: export.name,
                        universes: universes.clone(),
                    }),
                )));
                let members = definitions
                    .iter()
                    .zip(rec.exports())
                    .enumerate()
                    .map(|(index, (definition, held))| {
                        Member {
                            definition,
                            proof: held.proof,
                            value_sort: None,
                            universe_context: context.take(),
                            group: Some((index, rec.exports().len())),
                        }
                        .written(spelling)
                    })
                    .collect();
                each(CoreItem::Lets(members))?;
            }
            Item::Nominal(nominals) => {
                // The scheme its entries share, stated by its first form as a group's first member states the group's.
                let mut scheme = Some(nominals.universe_context());
                let forms = nominals
                    .entries()
                    .iter()
                    .map(|(name, entry)| nominal_written(*name, entry, scheme.take(), spelling))
                    .reduce(joined)
                    .expect("a declaration declares a name");
                each(CoreItem::Nominals(forms))?;
            }
        }
    }

    Ok(())
}

/// A definition a form implies, which is made of Core's term, as one of the term a print writes.
fn held_as<T: Printable>(made: &Definition) -> Definition<T> {
    Definition {
        name: made.name,
        kind: made.kind.clone(),
        universe_context: made.universe_context.clone(),
        proof: made.proof,
        value_sort: made.value_sort.as_ref().map(T::of_core),
        type_: T::of_core(&made.type_),
        body: T::of_core(&made.body),
    }
}

/// The row `definition` is the declaration of, where its value beneath its own binders is a call of that row.
fn foreign_row<T: Printable>(definition: &Definition<T>) -> Option<Arc<ForeignFunction>> {
    let Some(Subterm::Func(Func { telescope })) = definition.body.shape() else {
        return None;
    };
    match telescope.terminal().shape() {
        Some(Subterm::Foreign(foreign)) if foreign.declared == definition.name => {
            Some(Arc::clone(&foreign.function))
        }
        _ => None,
    }
}

/// A foreign row in its form, `foreign /f(Bytes) -> Bytes`: the row's name where it is not its declaration's path.
fn foreign_declared<T: Printable, D: Rendered>(
    definition: &Definition<T>,
    function: &ForeignFunction,
    spelling: &Rc<Spelling>,
) -> TopForeign<D> {
    let mut fields = Vec::<Decoration<D>>::new();
    if definition.name.qualifier().map(Qualifier::join).as_deref() != Some(function.name.as_str()) {
        fields.push(("name", text_value(function.name.as_str())));
    }

    TopForeign {
        doc: None,
        core: CoreHead {
            fields: decorated_fields(spelling, fields),
            name: definition.name,
        },
        vis_pub: false,
        label: declared_label(&definition.name),
        signature: function.signature().clone(),
    }
}

/// A test in its form, `test /t => value`, where it is the definition the form makes against the scope the spelling holds: `None` where the spelling holds none, or the test is another.
fn test_declared<T: Printable, D: Rendered>(
    definition: &Definition<T>,
    spelling: &Rc<Spelling>,
) -> Option<TopTest<D>> {
    if definition.kind != DefinitionKind::Test {
        return None;
    }
    let scope = spelling.form_scope.as_ref()?;
    let family = Global::Authored(scope.syntax.test.test_type.qualifier());
    let declaration = scope.entries.get(&family)?.inductive()?;
    let Some(Subterm::Func(Func { telescope })) = definition.body.shape() else {
        return None;
    };
    if !telescope.is_empty() {
        return None;
    }
    let value = telescope.terminal().clone();
    let made = Definition::test(definition.name, value.clone(), family, declaration);
    if made != *definition {
        return None;
    }

    Some(TopTest {
        word: WordAt::default(),
        core: CoreHead {
            fields: decorated_fields(spelling, Vec::new()),
            name: definition.name,
        },
        label: declared_label(&definition.name),
        body: written_term(value.clone(), &spelling.with_words(&value)),
    })
}

/// A head's decorator: its fields in Curios/Core proper, and none in a reader's spelling, which writes no decorator.
fn decorated_fields<D: Rendered>(
    spelling: &Spelling,
    fields: Vec<Decoration<D>>,
) -> Vec<DecoratorField<D>> {
    match spelling.writes_core_text() {
        true => decoration_fields(fields),
        false => Vec::new(),
    }
}

/// The label a declaration of `name` declares: its path's last segment, or a witness's identity.
fn declared_label(name: &Global) -> crate::Label {
    crate::Label::from(match name {
        Global::Authored(path) => path.last().to_string(),
        Global::Witness(id) => id.to_string(),
    })
}

/// One definition of an item, as Curios/Core declares it: with what its item holds beside it, and its place in a group where it is a member of one, with the group's size.
struct Member<'a, T: Shaped> {
    definition: &'a Definition<T>,
    proof: bool,
    value_sort: Option<&'a T>,
    /// The scheme it states: its own, or its group's where it is a group's first member, and none for a later one.
    universe_context: Option<&'a UniverseContext>,
    group: Option<(usize, usize)>,
}

impl<T: Printable> Member<'_, T> {
    /// This member under its decorator, as a `let`.
    fn written<D: Rendered>(self, spelling: &Rc<Spelling>) -> TopLet<D> {
        let definition = self.definition;
        let mut fields = definition_fields(
            &definition.kind,
            self.proof,
            self.value_sort,
            self.universe_context.and_then(universe_context_written),
            spelling,
        );
        // A group of one member is written as a `let` is, so it says it is a group.
        if let Some((_, 1)) = self.group {
            fields.insert(0, ("node", word_value("Rec")));
        }
        let written = |term: &T| written_term(term.clone(), &spelling.with_words(term));

        TopLet {
            word: WordAt::default(),
            doc: None,
            core: CoreHead {
                fields: decorated_fields(spelling, fields),
                name: definition.name,
            },
            vis_pub: false,
            label: declared_label(&definition.name),
            signature: LetSignature::Name {
                type_: D::stated(written(&definition.type_)),
                body: written(&definition.body),
            },
        }
    }
}

/// `nominals`' forms followed by `more`'s, which are of their kind, as a declaration's entries are.
fn joined<D: Rendered>(nominals: CoreNominals<D>, more: CoreNominals<D>) -> CoreNominals<D> {
    match (nominals, more) {
        (CoreNominals::Induct(mut forms), CoreNominals::Induct(more)) => {
            forms.extend(more);
            CoreNominals::Induct(forms)
        }
        (CoreNominals::Struct(mut forms), CoreNominals::Struct(more)) => {
            forms.extend(more);
            CoreNominals::Struct(forms)
        }
        (CoreNominals::Concept(mut forms), CoreNominals::Concept(more)) => {
            forms.extend(more);
            CoreNominals::Concept(forms)
        }
        _ => unreachable!("a declaration's entries are of one kind"),
    }
}

/// The nominal declaration `name`, whose entry is `nominal`, in its form, stating `scheme` where it is its group's first: its binders' words read off the terms it writes, so none reads like a name they mention.
fn nominal_written<T: Printable, D: Rendered>(
    name: Global,
    nominal: &Nominal<T>,
    scheme: Option<&UniverseContext>,
    spelling: &Rc<Spelling>,
) -> CoreNominals<D> {
    let terms = declaration_terms(nominal);
    let words = spelling.with_words_of(&terms, |frame| {
        nominal_declared::<T, Shown>(name, nominal, scheme, frame)
    });
    let mint = Minting::default();
    mint.allow_all(&terms);

    nominal_declared(name, nominal, scheme, Frame::new(&words, &mint))
}

/// The nominal declaration `name`, whose entry is `nominal`, in its form under `frame`, its decorator stating `scheme`, where it is handed one, and what else of the entry differs from what the form builds. A former is made of its entry, so nothing of one is written.
fn nominal_declared<T: Printable, D: Rendered>(
    name: Global,
    nominal: &Nominal<T>,
    scheme: Option<&UniverseContext>,
    frame: Frame<'_, D>,
) -> CoreNominals<D> {
    let mut form = match nominal {
        Nominal::Inductive(declaration) => {
            CoreNominals::Induct(vec![family_declared(&name, declaration, frame)])
        }
        Nominal::Struct(record) => {
            CoreNominals::Struct(vec![record_declared(record, frame).structure(&name)])
        }
        Nominal::Concept { record, .. } => {
            CoreNominals::Concept(vec![record_declared(record, frame).concept(&name)])
        }
    };

    let mut fields = Vec::<Decoration<D>>::new();
    if let Some(context) = scheme.and_then(universe_context_written) {
        fields.push(("universe_context", context));
    }
    fields.extend(entry_fields(nominal, frame));

    let fields = decorated_fields(frame.spelling, fields);
    match &mut form {
        CoreNominals::Induct(forms) => forms[0].core.fields = fields,
        CoreNominals::Struct(forms) => forms[0].core.fields = fields,
        CoreNominals::Concept(forms) => forms[0].core.fields = fields,
    }

    form
}

/// The terms a nominal declaration's form writes, whose names its binders' words must not read like and which bound what its render may build: each one its entry holds, the types of a family's parameters and indices and of its cases' payloads with their targets, or of a record's parameters and fields, and the sort it lands in.
fn declaration_terms<T: Printable>(nominal: &Nominal<T>) -> Vec<T> {
    let mut terms = Vec::new();
    let mut held = |term: &T| {
        terms.push(term.clone());
        false
    };
    match nominal {
        Nominal::Inductive(declaration) => {
            declaration.arity().any_term(&mut held);
            for (_, case) in declaration.constructors() {
                case.payload().any_term(&mut held);
            }
            held(declaration.result_sort());
        }
        Nominal::Struct(record) | Nominal::Concept { record, .. } => {
            record.arity.any_term(&mut held);
            held(&record.result_sort);
        }
    }

    terms
}

/// What a nominal declaration's entry holds beside what its form spells and its scheme: the polarities and the variances its elaboration filed; and a concept's superclass edges where they are not read off its record.
fn entry_fields<T: Printable, D: Rendered>(
    nominal: &Nominal<T>,
    frame: Frame<'_, D>,
) -> Vec<Decoration<D>> {
    let (polarities, variances) = match nominal {
        Nominal::Inductive(declaration) => (declaration.polarities(), declaration.variances()),
        Nominal::Struct(record) | Nominal::Concept { record, .. } => {
            (record.polarities.as_slice(), record.variances.as_slice())
        }
    };
    let mut fields = Vec::<Decoration<D>>::new();
    let listed = |values: Vec<String>| bracketed(values.into_iter().map(word_value).collect());
    if !polarities.is_empty() {
        fields.push((
            "polarities",
            listed(
                polarities
                    .iter()
                    .map(|polarity| format!("{polarity:?}"))
                    .collect(),
            ),
        ));
    }
    if !variances.is_empty() {
        fields.push((
            "variances",
            listed(
                variances
                    .iter()
                    .map(|variance| format!("{variance:?}"))
                    .collect(),
            ),
        ));
    }
    if let Nominal::Concept { concept, record } = nominal {
        let mut own = Vec::<Decoration<D>>::new();
        if concept.supers != concept_supers_read_off(record) {
            own.push((
                "supers",
                bracketed(
                    concept
                        .supers
                        .iter()
                        .map(|name| word_value(frame.spelling.symbol(name)))
                        .collect(),
                ),
            ));
        }
        if !own.is_empty() {
            fields.push(("concept", nested(own)));
        }
    }

    fields
}

/// The concepts a record's superclass edges reach, read off each edge's type, as a concept's are where its fields elaborate: the structure each edge's type is, whatever its parameters and the fields before it are opened at.
pub fn concept_supers_read_off<T: Printable>(record: &StructDecl<T>) -> Vec<Global> {
    let mut opened = 0;
    let mut variable = || {
        opened += 1;
        T::free_var(&Free::local(opened - 1, None))
    };
    let mut cursor = record.arity.cursor();
    while cursor.entry().is_some() {
        cursor.advance(variable());
    }
    let fields = cursor
        .body()
        .expect("a cursor past every entry holds its payload");

    let mut supers = Vec::new();
    let mut cursor = fields.cursor();
    while let Some(Entry { mark, domain, .. }) = cursor.entry() {
        if let (Plicity::Witness, Some(Subterm::StructType(applied))) = (mark, domain.shape()) {
            supers.push(applied.name);
        }
        cursor.advance(variable());
    }

    supers
}

/// The fields a declaration's decorator sets: its scheme where it has one, its kind where it is not one a declaration writes, its proof mark and the sort its value inhabits where it states them. A former's entry is no decorator's: it is the declaration's own form.
fn definition_fields<T: Printable, D: Rendered>(
    kind: &DefinitionKind,
    proof: bool,
    value_sort: Option<&T>,
    universe_context: Option<CoreValue<D>>,
    spelling: &Rc<Spelling>,
) -> Vec<Decoration<D>> {
    let mut fields = Vec::<Decoration<D>>::new();
    if let Some(context) = universe_context {
        fields.push(("universe_context", context));
    }
    match kind {
        DefinitionKind::Authored => {}
        DefinitionKind::Witness => fields.push(("kind", word_value("Witness"))),
        DefinitionKind::Test => fields.push(("kind", word_value("Test"))),
    }
    if proof {
        fields.push((
            "proof",
            value(tree(crate::Subterm::Literal(crate::Literal::Bool(true)))),
        ));
    }
    if let Some(sort) = value_sort {
        fields.push(("value_sort", value(written_term(sort.clone(), spelling))));
    }

    fields
}

#[cfg(test)]
mod form_tests;
#[cfg(test)]
mod spelling_tests;
#[cfg(test)]
mod test_support;
