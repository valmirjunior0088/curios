mod match_compile;
use match_compile::*;

use {
    super::{Context, Found, SortSite},
    crate::{AppliedToNames, Error},
    curios_abi::WireSignature,
    curios_common::{InfixOp, Plicity, Qualifier, Span, recurse},
    curios_core::{Build, Shaped},
    curios_num::Binary,
    curios_surface::{
        Apply, Arm, Blank, BytesSegment, DefSignature, EntryLabel, Field, FieldLabel, FuncParam,
        FuncSignature, FuncTypeParam, Hiding, Intrinsic, Label, Let, LetBinding, LetSignature,
        ListEntry, Literal, Lowered, LoweredPattern, Matrix, Name, Node, NumLit, Numeral, Pattern,
        PatternField, ProofLiteral, Row, Slot, StructEntry, StructLit, StructLitEntry,
        StructPattern, Subpattern, Subterm, Term, TupleField, TuplePattern, VariantPattern,
        WrittenAt, WrittenPlace, embed, foreign_declared, func_sugar_params,
        func_sugar_type_params, str_literal,
    },
    std::{
        cell::{Cell, RefCell},
        collections::{HashMap, HashSet, hash_map::Entry},
        rc::Rc,
    },
};

/// A lowered function's binders: `(plicity, core binder, domain)` per slot, paralleling the surface parameter list.
type LoweredParams = Vec<(Plicity, PlacedBinder, Lowered)>;

/// A binder as a scope closes over it: its identity beside its place among its declaration's written binders, which the scope's label keeps ([`Lowerer::placed`]).
pub type PlacedBinder = (curios_core::Free, WrittenPlace);

/// A source binder brought into lexical scope: the name it was written as, none where nothing names it, and the identity every reference to it lowers to.
///
/// Minted once, where the binder is introduced, and reused everywhere that binder is in scope — a progressively-extended parameter list re-enters the same identities rather than re-minting them, or an earlier domain and the body would disagree about which binder a name meant.
pub type Binder = (Option<String>, curios_core::Free);

/// A term read only where another comes out one way, where a `!` is refused: its action would run ahead of the term, whichever way that came out.
#[derive(Debug, Clone, Copy)]
enum Conditional {
    /// A match's guard ([`Error::GuardHoldsAction`]).
    Guard,
    /// The second operand of `op`, which its first settles by coming out as `settles` ([`Error::OperandHoldsAction`]).
    After { op: InfixOp, settles: bool },
}

impl Conditional {
    /// What refuses a `!` in it.
    fn refusal(self) -> Error {
        match self {
            Conditional::Guard => Error::GuardHoldsAction,
            Conditional::After { op, settles } => Error::OperandHoldsAction { op, settles },
        }
    }
}

/// What a name in lexical scope stands for.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Scoped {
    Binder(curios_core::Free),
    /// Nothing yet: the name a `let` of a block binds, while the type and the value it is bound to are read. It hides what it would name outside, so a value that writes it is refused rather than read as another binding's.
    Unbound {
        /// Whether what the name is bound to is a function, whose own call the name may have been meant as.
        function: bool,
        /// The pattern that binds it, where it may have been meant as the head of a function ([`applied_to_names`]).
        applied: Option<Rc<AppliedToNames>>,
    },
}

/// The named binders in lexical scope, innermost last, beside the places each written name stands at among them: a name resolves to its innermost binder by one lookup, where a search would read every binder above it — a parameter list reads each annotation under all the parameters before it.
#[derive(Default)]
struct LexicalScope {
    binders: Vec<(String, Scoped)>,
    places: HashMap<String, Vec<usize>>,
}

impl LexicalScope {
    fn len(&self) -> usize {
        self.binders.len()
    }

    /// Enter `binders`, each that a name names: one nothing names holds its position, and no reference reaches it.
    fn extend(&mut self, binders: impl IntoIterator<Item = Binder>) {
        for (name, free) in binders {
            if let Some(name) = name {
                self.enter(name, Scoped::Binder(free));
            }
        }
    }

    /// Enter the names of `binders` as standing for nothing yet, `function` being whether a function is what they are bound to, and `applied` the pattern that binds them where it may have been meant as one's head.
    fn withhold(&mut self, binders: &[Binder], function: bool, applied: Option<AppliedToNames>) {
        let applied = applied.map(Rc::new);
        for name in binders.iter().filter_map(|(name, _)| name.clone()) {
            let applied = applied.clone();
            self.enter(name, Scoped::Unbound { function, applied });
        }
    }

    fn enter(&mut self, name: String, scoped: Scoped) {
        self.places
            .entry(name.clone())
            .or_default()
            .push(self.binders.len());
        self.binders.push((name, scoped));
    }

    /// Leave every binder entered past `mark`.
    fn truncate(&mut self, mark: usize) {
        for (name, _) in self.binders.drain(mark..) {
            let places = self
                .places
                .get_mut(&name)
                .expect("a binder in scope has its place");
            places.pop();
            if places.is_empty() {
                self.places.remove(&name);
            }
        }
    }

    /// What the innermost binder written `name` stands for.
    fn innermost(&self, name: &str) -> Option<Scoped> {
        let place = self.places.get(name)?.last()?;
        Some(self.binders[*place].1.clone())
    }

    /// Whether a binder written `name` is in scope, whatever hides it.
    fn binds(&self, name: &str) -> bool {
        self.places.get(name).is_some_and(|places| {
            places
                .iter()
                .any(|place| matches!(self.binders[*place].1, Scoped::Binder(_)))
        })
    }

    /// The names in scope, outermost first.
    fn names(&self) -> impl Iterator<Item = &str> {
        self.binders.iter().map(|(name, _)| name.as_str())
    }
}

/// The prefixes of one list of binders, lowered under in turn, each at least as long as the last: a telescope's annotations, each reading the binders before it. The scope grows by the binders a prefix adds over the last and stands again as it did before the first once the prefixes are dropped, where binding each prefix afresh would enter it whole at every annotation.
pub struct Prefixes<'l, 'p> {
    scope: &'l RefCell<LexicalScope>,
    binders: &'p [Binder],
    /// The scope's length before the first prefix.
    mark: usize,
    /// How many of `binders` are in scope.
    entered: usize,
}

impl Prefixes<'_, '_> {
    /// `body` lowered with the first `count` binders in scope.
    pub fn under<T>(
        &mut self,
        count: usize,
        body: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        assert!(
            count >= self.entered,
            "a prefix is at least as long as the last"
        );
        self.scope
            .borrow_mut()
            .extend(self.binders[self.entered..count].iter().cloned());
        self.entered = count;
        body()
    }
}

impl Drop for Prefixes<'_, '_> {
    fn drop(&mut self) {
        self.scope.borrow_mut().truncate(self.mark);
    }
}

/// A region's ordered lexical and sequencing context. Keeping bindings beside bangs lets a nested expression contribute its entire continuation without losing the scope of its local names or inventing a new monadic region. Each frame closes over the frames after it; adjacent ordinary bindings are emitted as one flat Core block.
pub enum RegionFrame {
    Bang {
        binder: curios_core::Free,
        action: Lowered,
        span: Option<Span>,
    },
    Let {
        binder: curios_core::Free,
        type_: Lowered,
        value: Lowered,
    },
    /// `binder` held to the shape `pattern` writes by an arm of one row, which binds `bound`, the leaves the pattern writes, in their order.
    Held {
        binder: curios_core::Free,
        pattern: LoweredPattern,
        span: Option<Span>,
        bound: Vec<curios_core::Free>,
    },
}

/// A statement's minted names and its context, kept apart so the following statement can be read under those exact names before the context is closed.
struct LoweredBinding {
    binders: Vec<Binder>,
    /// Whether what it binds is a function.
    function: bool,
    frames: Vec<RegionFrame>,
}

pub struct Lowerer<'a, 'b> {
    context: &'a Context<'b>,
    /// The declaration this lowers, which a lint names its binders by: the one identity a later lowering of the declaration unchanged gives them too. `None` for an entry's final term.
    declaration: Option<curios_core::Global>,
    /// The enclosing local binders (function and `let` binders, match-arm patterns), innermost last. A bare reference whose spelling appears here resolves to the innermost such binder rather than a like-named module binding — see [`Self::resolve_name`]. Compiler-minted binders are never registered: nothing can write their name.
    scope: RefCell<LexicalScope>,
    /// Every written binder, with where it was written, `_` among them, which no reference reaches and a proof the elaborator writes may still read — the candidates for an unread site, read by [`Self::flush`] once the whole declaration is lowered, since a goal anywhere in it or a mention in its declared type is decided after the binder's scope closes.
    candidates: RefCell<Candidates>,
    /// What the module's scope binds under each name a written binder of the declaration hides, asked once a name ([`Self::note_hiding`]): none where it binds nothing there.
    hidden: RefCell<HashMap<String, Option<Qualifier>>>,
    /// Every `let` whose value runs no action, by the places of the binders its pattern writes: an unread `let` where nothing reads any of them ([`Self::flush`]).
    lets: RefCell<Vec<LetCandidate>>,
    /// Where the pattern of each of [`Self::lets`] was written, by which one lowered again is known.
    noted: RefCell<HashSet<Span>>,
    /// The binder identities some reference resolved to.
    used: RefCell<HashSet<curios_core::Free>>,
    /// Each bare name nothing in scope answered, with the binder it lowered to, in the order they were read: what a `let` further down a block is held to ([`Self::note_below`]).
    missed: RefCell<Vec<(String, curios_core::Free)>>,
    /// Whether a written `?` was lowered: a declaration holding one is exempt, its binders being the goal's scope.
    saw_goal: Cell<bool>,
    /// The innermost term around the one in hand that holds no `!`; a lambda inside it lowers its body as a region of its own and clears it.
    conditional: Cell<Option<Conditional>>,
    /// Whether the pattern in hand is one of several alternatives of an arm ([`Self::alternative`]).
    alternating: Cell<bool>,
    /// Where each name stands that is the whole entry of a structure pattern's field ([`Self::pattern_label`]).
    fields: RefCell<HashSet<Span>>,
    /// The arms being lowered whose name renames their match's head, by where the name is bound ([`Self::watch_renaming`]).
    renamings: RefCell<HashMap<Span, Renaming>>,
}

/// An arm's name that renames its match's head, while the arm is lowered.
struct Renaming {
    /// The head, as it is written.
    head: String,
    /// What the head's name stands for where the match does: a binder, or nothing local.
    stands: Option<Scoped>,
    /// Whether the arm's name is read where the head's names something else, so that one does not do for the other.
    hidden: bool,
}

/// One written binder: its spelling, its identities, its span, and whether an unread site may be recorded of it.
struct Candidate {
    /// What names it, none for a written `_`.
    name: Option<String>,
    /// One for each time its text is lowered: an arm's body is lowered once for each of the arm's alternatives, and the binder is read where any lowering of it is.
    ids: Vec<curios_core::Free>,
    span: Span,
    /// Whether a lint reads it: a binder a term or a parameter list binds, which nothing reading it is a fact about. A telescope's binder is kept where it stands and never linted — a Π-type's, a declaration head's, a payload's, a field's — since a reference in the declaration reads it as part of a type, and one nothing reads is how a type is written. A `_` there is a site even so, for a proof of the type may read it ([`curios_core::Unread::Wildcard`]).
    linted: bool,
    /// What it binds, which a place answers it as.
    binds: curios_core::Binds,
    /// Whether it is written as a name that states no type where its form takes one: a lambda's parameter or a `let`'s binder with no annotation ([`curios_surface::Mints::untyped`]).
    untyped: bool,
    /// Whether it is a `_` written in the pattern of one of several alternatives of an arm ([`Lowerer::alternative`]).
    alternative: bool,
}

/// The written binders of a declaration in the order they are first lowered, a binder's place among them its ordinal, each found by where it is written and by any identity minted for it: a declaration binds as many names as it has lines, so none is looked for among them all.
#[derive(Default)]
struct Candidates {
    entries: Vec<Candidate>,
    by_span: HashMap<Span, usize>,
    by_binder: HashMap<curios_core::Free, usize>,
}

impl Candidates {
    /// The place of the binder written where `candidate` is: its own, now last, or that of the one already there, whose text is being lowered again.
    fn written(&mut self, candidate: Candidate) -> usize {
        match self.by_span.entry(candidate.span.clone()) {
            Entry::Occupied(held) => *held.get(),
            Entry::Vacant(place) => {
                let place = *place.insert(self.entries.len());
                self.entries.push(candidate);
                place
            }
        }
    }

    /// Give the binder at `place` the identity `id`, minted for one lowering of its text.
    fn bind(&mut self, place: usize, id: curios_core::Free) {
        self.entries[place].ids.push(id);
        self.by_binder.insert(id, place);
    }

    /// The place of the binder `id` was minted for: none for one the lowering minted for no written binder.
    fn place(&self, id: &curios_core::Free) -> Option<usize> {
        self.by_binder.get(id).copied()
    }

    /// The binder `id` was minted for, to note something of.
    fn binder_mut(&mut self, id: &curios_core::Free) -> Option<&mut Candidate> {
        let place = self.place(id)?;
        Some(&mut self.entries[place])
    }
}

/// `place`, a written binder's among its declaration's, as a record keeps it.
fn ordinal(place: usize) -> u32 {
    u32::try_from(place).expect("a declaration's binders fit a u32")
}

/// One `let` whose value runs no action: what its pattern names where it is one binder with a name, where the pattern was written, and the places of the binders it writes among the declaration's candidates.
struct LetCandidate {
    name: Option<String>,
    span: Option<Span>,
    /// The whole pattern, from its head where it is a structure's or a constructor's.
    pattern: Option<Span>,
    /// Where the value is placed ([`Lowered::place`]).
    value: Option<curios_core::Extent>,
    places: Vec<usize>,
    /// Whether the pattern is its one binder, a name or a `_`.
    bare: bool,
    /// Where each part of the pattern that holds the value to a case stands ([`held_cases`]).
    cases: Vec<Option<Span>>,
}

/// A definition's signature as the lowering holds it, a declaration's or a local `let`'s that states all one does: what was written, and the binders of its parameters when it is the function-definition sugar `f(params) -> output => body`.
///
/// The sugar's telescope becomes both a Π-type's binders and the body lambda's, and the leaves are minted once, here, so a parameter is one identity in both. A mention in the result type is then a use of the binder the body binds, with nothing to pair afterwards, and the Π's binder carries the written place the lambda's does, so a proof the elaborator writes in the type credits the same binder.
pub struct Signature<'s> {
    written: &'s DefSignature,
    leaves: Vec<Binder>,
}

impl<'a, 'b> Lowerer<'a, 'b> {
    pub fn new(context: &'a Context<'b>, declaration: Option<curios_core::Global>) -> Self {
        Self {
            context,
            declaration,
            scope: RefCell::default(),
            candidates: RefCell::default(),
            hidden: RefCell::new(HashMap::new()),
            lets: RefCell::new(Vec::new()),
            noted: RefCell::new(HashSet::new()),
            used: RefCell::new(HashSet::new()),
            missed: RefCell::new(Vec::new()),
            saw_goal: Cell::new(false),
            conditional: Cell::new(None),
            alternating: Cell::new(false),
            fields: RefCell::new(HashSet::new()),
            renamings: RefCell::new(HashMap::new()),
        }
    }

    /// `written` with its parameters minted, when it is the function-definition sugar: what [`Self::signature_type`] and [`Self::signature_value`] lower, in whichever order the site needs.
    pub fn signature<'s>(&self, written: &'s DefSignature) -> Signature<'s> {
        let leaves = match written {
            DefSignature::Func(FuncSignature { params, .. }) => self.mint_written(
                param_labels(&func_sugar_params(params)),
                curios_core::Binds::Parameter,
            ),
            DefSignature::Name { .. } => Vec::new(),
        };
        Signature { written, leaves }
    }

    /// The type a signature declares, under `declared` where the site spans it. The sugar's is the Π-type over its parameters: a plain name is the binder its lambda binds, while a compound pattern has no one name to give, so its slot is anonymous and its leaves are out of every domain's and the output's scope.
    pub fn signature_type(
        &self,
        signature: &Signature,
        declared: Option<&Span>,
    ) -> Result<Lowered, Error> {
        let (params, output) = match signature.written {
            DefSignature::Name { type_, .. } => return self.term(type_),
            DefSignature::Func(FuncSignature { params, output, .. }) => (params, output),
        };
        // Read off the lambda the sugar's body is, whose patterns are the ones `signature` minted its leaves from: a member with no binder is that lambda's `_`, one leaf nothing can name.
        let mut seen = 0;
        let binders = func_sugar_params(params)
            .iter()
            .map(|param| {
                let leaves = pattern_labels(&param.pattern).len();
                let binder = match &param.pattern {
                    Pattern::Binder(_) | Pattern::Wildcard(_) => signature.leaves[seen].clone(),
                    Pattern::Tuple(_) | Pattern::Struct { .. } | Pattern::Variant { .. } => {
                        (None, self.context.fresh_binder(None))
                    }
                };
                seen += leaves;
                binder
            })
            .collect::<Vec<_>>();
        let lowered = self.func_type_over(&func_sugar_type_params(params), &binders, || {
            self.term(output)
        });
        match declared {
            Some(span) => lowered
                .map(|type_| self.context.placed(span, type_))
                .map_err(|error| error.at(span.clone())),
            None => lowered,
        }
    }

    /// The value a signature binds: the sugar's is the lambda over its parameters, and a plain one is its body, lowered as `lower_value` lowers a value at the site.
    pub fn signature_value(
        &self,
        signature: &Signature,
        lower_value: impl FnOnce(&Term) -> Result<Lowered, Error>,
    ) -> Result<Lowered, Error> {
        match signature.written {
            DefSignature::Func(FuncSignature { params, body, .. }) => {
                self.abstract_value(&func_sugar_params(params), &signature.leaves, body)
            }
            DefSignature::Name { body, .. } => lower_value(body),
        }
    }

    /// Where each written binder of the declaration this lowered stands, and the written sites no written name reads, read now that every binder's scope has closed and every mention has been seen: each binder nothing referenced, each written `_`, and each `let` that runs no action and none of whose binders anything referenced. A declaration holding a written goal records none: its binders are what the goal's report lists for the author to use next.
    fn flush(&self) {
        let held = self.candidates.borrow();
        let candidates = &held.entries;
        let binder = |place: &usize| curios_core::WrittenBinder {
            declaration: self.declaration,
            ordinal: ordinal(*place),
        };
        // Where every written binder stands, read or not, whatever else the declaration holds: what a local answers it is bound at.
        self.context.written(
            candidates
                .iter()
                .enumerate()
                .filter_map(|(place, candidate)| {
                    Some((
                        binder(&place),
                        self.context.extent(&candidate.span)?,
                        candidate.binds,
                    ))
                }),
        );
        // Where a type hint stands: every written binder that states no type where its form takes one, a declaration holding a goal's among them.
        self.context.untyped(
            candidates
                .iter()
                .enumerate()
                .filter(|(_, candidate)| candidate.untyped)
                .map(|(place, _)| binder(&place)),
        );
        if self.saw_goal.get() {
            return;
        }
        let used = self.used.borrow();
        let unread = |place: &usize| !candidates[*place].ids.iter().any(|id| used.contains(id));
        let binders = (0..candidates.len())
            .filter(|place| {
                let candidate = &candidates[*place];
                (candidate.linted || candidate.name.is_none()) && unread(place)
            })
            .map(|place| match &candidates[place].name {
                Some(name) => curios_core::Unread::Binder {
                    name: name.clone(),
                    at: self.context.extent(&candidates[place].span),
                    binder: binder(&place),
                    field: self.fields.borrow().contains(&candidates[place].span),
                },
                None => curios_core::Unread::Wildcard {
                    alternative: candidates[place].alternative,
                    in_type: !candidates[place].linted,
                    at: self.context.extent(&candidates[place].span),
                    binder: binder(&place),
                },
            });
        let lets = self
            .lets
            .borrow()
            .iter()
            .filter(|let_| let_.places.iter().all(unread))
            .map(|let_| curios_core::Unread::Let {
                name: let_.name.clone(),
                at: let_
                    .span
                    .as_ref()
                    .and_then(|span| self.context.extent(span)),
                pattern: let_
                    .pattern
                    .as_ref()
                    .and_then(|span| self.context.extent(span)),
                value: let_.value,
                binders: let_.places.iter().map(binder).collect(),
                bare: let_.bare,
                cases: let_
                    .cases
                    .iter()
                    .map(|span| span.as_ref().and_then(|span| self.context.extent(span)))
                    .collect(),
            })
            .collect::<Vec<_>>();
        self.context.unread(binders.chain(lets));
    }

    /// Note `binding`, whose pattern wrote `binders`, as a `let` that runs no action, once however often its text is lowered: one none of whose binders anything reads is an unread site, beside the cases its pattern holds the value to, which what follows may rest on with no name of its own. Where a binder it writes is no candidate, a leaf placed nowhere, nothing is noted.
    fn note_let(&self, binding: &LetBinding, binders: &[Binder], value: &Lowered) {
        let span = pattern_span(&binding.binder);
        let mut noted = self.noted.borrow_mut();
        if span.as_ref().is_some_and(|span| noted.contains(span)) {
            return;
        }
        let candidates = self.candidates.borrow();
        let Some(places) = binders
            .iter()
            .map(|(_, id)| candidates.place(id))
            .collect::<Option<Vec<_>>>()
        else {
            return;
        };
        let name = match &binding.binder {
            Pattern::Binder(label) => Some(label.to_string()),
            Pattern::Wildcard(_)
            | Pattern::Tuple(_)
            | Pattern::Struct { .. }
            | Pattern::Variant { .. } => None,
        };
        noted.extend(span.clone());
        self.lets.borrow_mut().push(LetCandidate {
            name,
            span,
            pattern: whole_pattern(&binding.binder),
            value: value.place(),
            places,
            bare: matches!(&binding.binder, Pattern::Binder(_) | Pattern::Wildcard(_)),
            cases: held_cases(&binding.binder),
        });
    }

    /// Mint one binder identity per name no source writes, in order — a `foreign`'s operands and what a call that does not return is wanted at. Nothing is brought into scope: the caller decides where each binder is visible, and the identity it holds is the one every such region re-enters.
    ///
    /// A binder nothing names still gets an identity — it occupies a binder position — but no reference can reach it. A binder minted here is placed nowhere and never linted; a written one is minted by [`Self::mint_placed`] or `Self::mint_written`.
    pub fn mint(&self, names: impl IntoIterator<Item = Option<String>>) -> Vec<Binder> {
        names
            .into_iter()
            .map(|name| {
                let id = self.context.fresh_binder(name.as_deref());
                (name, id)
            })
            .collect()
    }

    /// [`Self::mint`] for written binders a lint reads, each binding what `binds` says: one that carries a span becomes a candidate, whatever its name begins with, and a written `_` among them, whose place a proof the elaborator writes credits as it credits a named binder's.
    fn mint_written(
        &self,
        labels: impl IntoIterator<Item = (Option<String>, Option<Span>)>,
        binds: curios_core::Binds,
    ) -> Vec<Binder> {
        self.mint_candidates(labels, true, binds)
    }

    /// Note that `binder` was stated at `type_`, lowered as written: a parameter whose stated type ends in a sort is a type parameter ([`curios_core::Term::ends_in_sort`]). Nothing for a binder no candidate holds, and for one binding anything but a parameter.
    pub fn stated(&self, binder: curios_core::Free, type_: &Lowered) {
        if !type_.ends_in_sort() {
            return;
        }
        let mut candidates = self.candidates.borrow_mut();
        if let Some(candidate) = candidates.binder_mut(&binder)
            && candidate.binds == curios_core::Binds::Parameter
        {
            candidate.binds = curios_core::Binds::TypeParameter;
        }
    }

    /// Note that `binder`, written as a name where its form takes a type, states none: a lambda's parameter or a `let`'s binder with no annotation. Nothing for a binder no candidate holds.
    fn unstated(&self, binder: curios_core::Free) {
        if let Some(candidate) = self.candidates.borrow_mut().binder_mut(&binder) {
            candidate.untyped = true;
        }
    }

    /// `binder` as a scope closes over it, with its place among the declaration's written binders: none for one the lowering minted for no written binder.
    pub fn placed(&self, binder: curios_core::Free) -> PlacedBinder {
        let place = self.candidates.borrow().place(&binder);
        (binder, WrittenPlace(place.map(ordinal)))
    }

    /// `Self::mint_written` for a telescope's binders, whose names no lint reads ([`Candidate::linted`]), each binding what `binds` says: each is kept where it stands, so it is answered where it is bound and read, as a written binder is.
    pub fn mint_placed(
        &self,
        labels: impl IntoIterator<Item = (Option<String>, Option<Span>)>,
        binds: curios_core::Binds,
    ) -> Vec<Binder> {
        self.mint_candidates(labels, false, binds)
    }

    /// Mint `labels` as written binders binding what `binds` says, each that carries a span a candidate `linted` says whether a lint reads.
    fn mint_candidates(
        &self,
        labels: impl IntoIterator<Item = (Option<String>, Option<Span>)>,
        linted: bool,
        binds: curios_core::Binds,
    ) -> Vec<Binder> {
        labels
            .into_iter()
            .map(|(name, span)| {
                let hint = name.as_deref();
                let Some(span) = span else {
                    let id = self.context.fresh_binder(hint);
                    return (name, id);
                };
                // A candidate is minted with its place among the declaration's candidates, which every local opened from it inherits: how a read no written name makes is traced back to the lint it answers. A binder written where one already was is that one lowered again.
                let mut candidates = self.candidates.borrow_mut();
                let place = candidates.written(Candidate {
                    name: name.clone(),
                    ids: Vec::new(),
                    span,
                    linted,
                    binds,
                    untyped: false,
                    alternative: false,
                });
                let id = self.context.fresh_binder(hint);
                candidates.bind(place, id);
                (name, id)
            })
            .collect()
    }

    /// The binders of a written lambda's parameters, each written as a name with no annotation noted as stating no type.
    fn mint_params(&self, params: &[FuncParam]) -> Vec<Binder> {
        let binders = self.mint_written(param_labels(params), curios_core::Binds::Parameter);
        let mut leaves = binders.iter();
        for param in params {
            let own = leaves
                .by_ref()
                .take(pattern_labels(&param.pattern).len())
                .collect::<Vec<_>>();
            if let (Pattern::Binder(_) | Pattern::Wildcard(_), None, [(_, binder)]) =
                (&param.pattern, &param.annotation, own.as_slice())
                && param.plicity != Plicity::Witness
            {
                self.unstated(*binder);
            }
        }

        binders
    }

    /// Lower `body` with already-minted `binders` in scope, then restore the previous scope.
    ///
    /// The scope is a stack, so a shadowing inner binder simply sits above the outer one, and [`Self::resolve_name`] reads the innermost binder of a name. A flat `let` block holds one mark around its loop instead, restoring it on either success or refusal.
    pub fn bound<T>(
        &self,
        binders: &[Binder],
        body: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        self.entered(|scope| scope.extend(binders.iter().cloned()), body)
    }

    /// Lower `body`, the type and the value `binders` are bound to by `pattern`, where their names stand for nothing yet ([`Scoped::Unbound`]), `function` being whether the value is a function, then restore the previous scope.
    fn binding<T>(
        &self,
        binders: &[Binder],
        pattern: &Pattern,
        function: bool,
        body: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        self.entered(
            |scope| scope.withhold(binders, function, applied_to_names(pattern)),
            body,
        )
    }

    fn entered<T>(
        &self,
        enter: impl FnOnce(&mut LexicalScope),
        body: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        let mark = {
            let mut scope = self.scope.borrow_mut();
            let mark = scope.len();
            enter(&mut scope);
            mark
        };

        let result = body();
        self.scope.borrow_mut().truncate(mark);
        result
    }

    /// What a call of a `foreign` declaration written `signature` takes and answers ([`foreign_declared`]), a call that does not return wanted at a type of a sort of the declaration's own. No binder has a hint: a declaration writes no operand name, and the binder for what a call that does not return is wanted at is the compiler's own.
    pub fn foreign(&self, signature: &WireSignature) -> curios_core::Telescope<Lowered, Lowered> {
        foreign_declared(
            signature,
            &self.context.syntax(),
            || self.context.built_sort(curios_core::SortForm::Type),
            embed,
            |label| self.mint([label.map(str::to_string)]).remove(0).1,
        )
    }

    /// Lowers a *value* body — a `def`'s body, a witness field, or the entrypoint tail. A value body is a region root; each `!` hoists here (never past a boundary — a lambda body or a match arm re-roots) and is rewired through `/std/ops/Monad/bind`, whose `use` binder resolves the `Monad` witness per site. Type expressions go through [`Self::term`], where an annotation keeps its own expectation.
    pub fn value(&self, term: &Term) -> Result<Lowered, Error> {
        self.region(term)
    }

    pub fn term(&self, term: &Term) -> Result<Lowered, Error> {
        // With room to recurse, as [`Self::region`] and [`Self::collect`] take it: every child a term holds is lowered through one of the three, so a nesting is a nesting of these.
        recurse(|| self.term_within(term))
    }

    fn term_within(&self, term: &Term) -> Result<Lowered, Error> {
        let span = term.span().cloned();
        let elaborated = match span.as_ref() {
            Some(s) => self
                .subterm(term.as_subterm(), Some(s))
                .map_err(|error| error.at(s.clone()))?,
            None => self.subterm(term.as_subterm(), None)?,
        };
        Ok(match span {
            Some(s) => self.context.placed(&s, elaborated),
            None => elaborated,
        })
    }

    /// Lower a type in an input position. The role is lexical, so every written `Type` inside a nested higher-kinded domain remains eligible for declaration generalization.
    pub fn input_type(&self, term: &Term) -> Result<Lowered, Error> {
        self.context
            .with_universe_role(curios_core::UniverseRole::Generalizable, || self.term(term))
    }

    /// A dependent Π-type over `params`: each parameter type sees the *preceding* parameters' binders and the output sees them all, so they lower under a progressively-extended scope. The output is produced by the caller under those binders rather than lowered from a written term, so a declaration whose result the compiler fixes — a `test`'s `/std/Test` — closes an already-resolved core term under the written telescope instead of spelling a surface name it may not be able to import.
    pub fn func_type_under(
        &self,
        params: &[FuncTypeParam],
        output: impl FnOnce() -> Result<Lowered, Error>,
    ) -> Result<Lowered, Error> {
        let binders = self.mint_placed(
            params
                .iter()
                .map(|param| telescope_label(param.plicity, param.binder.as_ref())),
            curios_core::Binds::Parameter,
        );
        self.func_type_over(params, &binders, output)
    }

    /// [`Self::func_type_under`] over binders already minted, one per parameter.
    fn func_type_over(
        &self,
        params: &[FuncTypeParam],
        binders: &[Binder],
        output: impl FnOnce() -> Result<Lowered, Error>,
    ) -> Result<Lowered, Error> {
        let mut prefixes = self.prefixes(binders);
        let mut lowered = Vec::with_capacity(params.len());
        for (index, param) in params.iter().enumerate() {
            let domain = prefixes.under(index, || self.input_type(&param.type_))?;
            self.stated(binders[index].1, &domain);
            lowered.push((param.plicity, self.placed(binders[index].1), domain));
        }
        let output = prefixes.under(binders.len(), output)?;
        Ok(Lowered::func_type_marked(lowered, output))
    }

    /// The prefixes of `binders`, each to be lowered under in turn ([`Prefixes`]).
    pub fn prefixes<'p>(&self, binders: &'p [Binder]) -> Prefixes<'_, 'p> {
        Prefixes {
            scope: &self.scope,
            binders,
            mark: self.scope.borrow().len(),
            entered: 0,
        }
    }

    /// Abstract a value region under a telescope.
    fn abstract_value(
        &self,
        params: &[FuncParam],
        binders: &[Binder],
        body: &Term,
    ) -> Result<Lowered, Error> {
        let conditional = self.conditional.replace(None);
        let body = self.bound(binders, || self.region(body));
        self.conditional.set(conditional);
        let (params, body) = self.lower_func_params(params, binders, body?)?;
        Ok(Lowered::func_marked(params, body))
    }

    /// What `lower` answers of a guard's term, where a `!` is refused.
    pub fn guard<T>(&self, lower: impl FnOnce() -> Result<T, Error>) -> Result<T, Error> {
        self.read_where(Conditional::Guard, lower)
    }

    /// What `lower` answers of the term `conditional` is, where a `!` is refused: that set while it lowers and put back after it, whatever it answers.
    fn read_where<T>(
        &self,
        conditional: Conditional,
        lower: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        let around = self.conditional.replace(Some(conditional));
        let lowered = lower();
        self.conditional.set(around);
        lowered
    }

    /// What `lower` answers of the pattern of an alternative, `several` being whether its arm writes others: the flag set while it lowers and put back after it, as [`Self::guard`]'s is.
    pub fn alternative<T>(
        &self,
        several: bool,
        lower: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        let alternating = self.alternating.replace(several);
        let lowered = lower();
        self.alternating.set(alternating);
        lowered
    }

    /// What a surface name resolves to where this lowerer stands — the same rule the `Subterm::Name` term-reference arm uses: what a door of its scope answers of it ([`Found`]), or a binder, one of the declaration's own or the one a name that resolved to nothing lowers to.
    pub fn resolve_name(&self, name: &Name) -> Result<Result<Found, curios_core::Free>, Error> {
        if name.is_abs() || !name.is_single() {
            // A path that names nothing refuses the declaration it is written in and no other, as a bare name does below: it lowers to the same binder nothing binds, and what failed is filed under it.
            return match self.context.resolve_term_name(name) {
                Ok(found) => Ok(Ok(found)),
                Err(error) => match error.into_unresolved() {
                    Ok(failure) => Ok(Err(self.context.unbound(&name.join(), failure))),
                    Err(error) => Err(error),
                },
            };
        }
        // A local binder shadows any like-named module binding, and the innermost one wins. Resolving here — rather than emitting the spelling for a later stage to re-resolve — is what makes shadowing exact: two binders written `go` are two identities from the start.
        let innermost = self.scope.borrow().innermost(name.head());
        match innermost {
            Some(Scoped::Binder(id)) => {
                self.used.borrow_mut().insert(id);
                self.note_hiding(name, id);
                self.note_renaming(id);
                return Ok(Err(id));
            }
            Some(Scoped::Unbound { function, applied }) => {
                let another =
                    self.scope.borrow().binds(name.head()) || self.context.hidden(name).is_some();
                let error = Error::BindingNamesItself {
                    name: name.head().to_string(),
                    another,
                    function,
                    applied: applied.map(Rc::unwrap_or_clone),
                };
                return Err(match name.span() {
                    Some(span) => error.at(span.clone()),
                    None => error,
                });
            }
            None => {}
        }
        match self.context.resolve_bare(name) {
            Some(found) => Ok(Ok(found)),
            // Unresolved, and `curios-elab` is what reports it — so this must lower to something no definition can ever be. A binder identity is unbound by construction (nothing closes over it) and carries the written name as its hint, so the diagnostic still names it; what this stage adds beside it is what the name could have meant, which only this stage can say.
            //
            // A root-level global would *not* do: `Qualifier::from([head])` is exactly what an entry-module `def helper` lowers to, so an unresolvable reference in a nested module would silently capture it.
            None => Ok(Err(self.unbound_here(
                name.head(),
                name.head(),
                curios_core::Sought::Binding,
            ))),
        }
    }

    /// Where `id`, the written binder `name` resolved to, hides what the module's scope binds under the name, record the use: what a mismatch at it names beside its report. The module's scope is asked once a name a declaration, its read recorded as resolution's is.
    fn note_hiding(&self, name: &Name, id: curios_core::Free) {
        let hidden = *self
            .hidden
            .borrow_mut()
            .entry(name.head().to_string())
            .or_insert_with(|| match self.context.hidden(name) {
                Some(Found::Declaration(target)) => Some(target),
                _ => None,
            });
        let Some(hidden) = hidden else {
            return;
        };
        let candidates = self.candidates.borrow();
        let Some(place) = candidates.place(&id) else {
            return;
        };
        let candidate = &candidates.entries[place];
        let at = name.span().and_then(|span| self.context.extent(span));
        if let (Some(at), Some(bound)) = (at, self.context.extent(&candidate.span)) {
            self.context.hiding(Hiding {
                at,
                bound,
                hides: curios_core::Global::Authored(hidden),
            });
        }
    }

    /// Watch the name bound at `binder`, which renames the match's head `head`, while its arm is lowered.
    pub fn watch_renaming(&self, binder: &Span, head: &str) {
        let renaming = Renaming {
            head: head.to_string(),
            stands: self.scope.borrow().innermost(head),
            hidden: false,
        };
        self.renamings.borrow_mut().insert(binder.clone(), renaming);
    }

    /// Whether the name bound at `binder` was read where the head it renames is hidden, its arm lowered.
    pub fn renaming_hidden(&self, binder: &Span) -> bool {
        self.renamings
            .borrow_mut()
            .remove(binder)
            .is_some_and(|renaming| renaming.hidden)
    }

    /// Where `id` is an arm's name that renames its match's head, ask whether the head's name still names the head where it is read, or the arm's name where the two are written alike.
    fn note_renaming(&self, id: curios_core::Free) {
        let mut renamings = self.renamings.borrow_mut();
        if renamings.is_empty() {
            return;
        }
        let candidates = self.candidates.borrow();
        let Some(renaming) = candidates
            .place(&id)
            .and_then(|place| renamings.get_mut(&candidates.entries[place].span))
        else {
            return;
        };
        let now = self.scope.borrow().innermost(&renaming.head);
        renaming.hidden |= now != renaming.stands && now != Some(Scoped::Binder(id));
    }

    /// The term a written name lowers to: the method a door answers it names, and the declaration or binder it resolves to otherwise ([`reference()`]).
    fn term_reference(&self, name: &Name) -> Result<Lowered, Error> {
        Ok(match self.resolve_name(name)? {
            Ok(Found::Method(target)) => Lowered::method(
                curios_core::Global::Authored(target.without_last()),
                target.last(),
            ),
            Ok(Found::Declaration(target)) => reference(curios_core::Mention::Declaration(
                curios_core::Global::Authored(target),
            )),
            Err(binder) => reference(curios_core::Mention::Local(binder)),
        })
    }

    // The meta-emitter: a string literal becomes a proof-carrying `/std/Str/Str` value `Str { bytes = <Bytes>, @valid = True/qed() }`. `valid` is erased, so at runtime `Str` collapses to its `Bytes` field — a literal costs exactly what a `Bytes` literal does.
    //
    // # Why the proof is one constant
    //
    // `/std/Str/Valid` is a decided proposition: reading the bytes from the first one lands back between characters. So the only inhabitant it has is `True/qed()`, which checks by *running* the scan over the literal rather than by traversing a derivation. An inductive family whose canonical inhabitant is one link per byte would make the *term* linear in the data, and elaboration, zonking, the printer and the certifier's typing judgment would all inherit it. With `Valid` decided, the compiler has nothing to know about how the library proves a literal valid.
    //
    // # What bounds a literal
    //
    // Reduction of the scan is linear in the literal's length, and it runs on `curios-core`'s closed machine — the explicit-stack evaluator both checkers enter for closed terms — so a character costs transitions and machine frames rather than a native reduction level, and guarded depth is flat in the length. No figure is quoted here; the bench's `str_literal_cost_measurements` carries the per-character price and the ceiling, and `a_str_literal_costs_transitions_rather_than_frames` is the ordinary assertion that holds the shape. A native scan intrinsic is refused (see `documentation/design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md`): it would bless one type's fold where the machine accelerates every closed fold on the same terms, `Str`'s and a user's alike.
    pub fn str_literal(&self, bytes: &[u8]) -> Lowered {
        let syntax = self.context.syntax();
        str_literal(&syntax.string, &syntax.proof, bytes)
    }

    /// A literal no intrinsic is at this stage: a string's, built from the registry's names, and a character's, left to elaboration.
    pub fn proof_literal(&self, literal: &ProofLiteral) -> Result<Lowered, Error> {
        match literal {
            // A character literal is a polymorphic literal like a numeral: elaboration realizes it — `/std/Char` by default, a numeric carrier where one is expected — so the certified value is built there, not here.
            ProofLiteral::Char(character) => Ok(Lowered::num_lit_char(character.value)),
            ProofLiteral::Str(string) => Ok(self.str_literal(string.value.as_bytes())),
        }
    }

    pub fn subterm(&self, term: &Subterm, span: Option<&Span>) -> Result<Lowered, Error> {
        Ok(match term {
            Subterm::Type => self.context.sort(span, curios_core::SortForm::Type)?,
            Subterm::Prop => self.context.sort(span, curios_core::SortForm::Prop)?,
            Subterm::Sort => self.context.sort(span, curios_core::SortForm::Sort)?,
            Subterm::Hole(()) => self.context.hole(),
            // A held place: `@_` and `use _` say nothing, and elaboration fills the slot as one left out is.
            Subterm::Held(()) => self.context.hole(),
            // A written goal `?`: a hole, but one zonk reports what elaboration determined for instead of splicing.
            Subterm::Goal(()) => {
                self.saw_goal.set(true);
                self.context.goal()
            }
            Subterm::Derive(()) => Lowered::derive(),
            Subterm::Form(form) => match *form {},
            // A string literal is the structure the registry names with its proof, and a character literal is elaboration's to realize, as a numeral is (see `proof_literal`).
            Subterm::ProofLiteral(literal) => self.proof_literal(literal)?,
            Subterm::Literal(literal) => Lowered::intrinsic(self.literal(span, literal)?),
            Subterm::Intrinsic(intrinsic) => {
                Lowered::intrinsic(intrinsic.try_map(&mut |operand| self.term(operand))?)
            }
            Subterm::NumLit(num_lit) => Lowered::num_lit(num_lit.value.clone()),
            Subterm::Infix(infix) => {
                Lowered::infix(infix.op, self.term(&infix.left)?, self.term(&infix.right)?)
            }
            Subterm::Name(name) => self.term_reference(name)?,
            Subterm::FuncType(ft) => self.func_type_under(&ft.params, || self.term(&ft.output))?,
            Subterm::Func(func) => {
                self.abstract_value(&func.params, &self.mint_params(&func.params), &func.body)?
            }
            Subterm::Apply(apply) => Lowered::apply_marked(
                self.term(&apply.head)?,
                apply
                    .arguments
                    .iter()
                    .map(|argument| Ok((argument.plicity, self.term(&argument.term)?)))
                    .collect::<Result<Vec<_>, Error>>()?,
            ),
            // A dependent Σ-type: each field type sees the preceding fields' labels, so they lower under a progressively-extended scope. The signature sugar `f(params) -> T` is undone here.
            Subterm::TupleType(tt) => {
                let binders = self.mint_placed(
                    tt.fields
                        .iter()
                        .map(|field| telescope_label(Plicity::Explicit, field.binder.as_ref())),
                    curios_core::Binds::TupleField,
                );
                let mut prefixes = self.prefixes(&binders);
                let mut fields = Vec::with_capacity(tt.fields.len());
                for (index, param) in tt.fields.iter().enumerate() {
                    let type_ = param.desugared_type();
                    let lowered = prefixes.under(index, || self.term(&type_))?;
                    fields.push((self.placed(binders[index].1), lowered));
                }
                Lowered::tuple_type(fields)
            }
            // The definition sugar `f(params) => value` is undone here.
            Subterm::Tuple(tuple) => Lowered::tuple_named(
                tuple
                    .fields
                    .iter()
                    .map(|field| {
                        Ok((
                            field.label.as_ref().map(|label| label.to_string()),
                            self.term(&field.desugared_value())?,
                        ))
                    })
                    .collect::<Result<Vec<_>, Error>>()?,
            ),
            Subterm::Proj(proj) => {
                let head = self.term(&proj.head)?;
                match &proj.field {
                    Field::Index(index) => Lowered::proj_position(head, *index),
                    Field::Label(label) => Lowered::proj_label(head, self.field_label(label)),
                }
            }
            // A struct literal lowers to a `curios_surface::WrittenStruct` carrying the resolved (qualified) struct name, no parameters (core elaboration mints metavariables for them), its `..base` spread's base, and the written entries — plain field values with the names they are written under (which elaborate meets with the declared ones and drops) and `use <term>` fills for a concept's `use`-marked positions — stated at its head's type where the head is applied ([`Self::headed`]). Construction privacy is enforced in core (`elaborate_struct`), alongside projection privacy.
            Subterm::StructLit(lit) => {
                let head = self.resolve_nominal(&lit.head)?;
                let spread = match &lit.spread {
                    Some(base) => Some(self.term(base)?),
                    None => None,
                };
                let entries = lit
                    .entries
                    .iter()
                    .map(|entry| match entry {
                        StructLitEntry::Field(field) => Ok((
                            StructEntry::Field(self.literal_label(field)),
                            self.term(&field.desugared_value())?,
                        )),
                        StructLitEntry::Implicit(field) => {
                            let value = field.desugared_value();
                            Ok((
                                StructEntry::Implicit(self.literal_label(field)),
                                self.term(&value)?,
                            ))
                        }
                        StructLitEntry::Use(term) => Ok((StructEntry::Use, self.term(term)?)),
                    })
                    .collect::<Result<Vec<_>, Error>>()?;

                self.struct_literal(lit, span, head, spread, entries)?
            }
            Subterm::Match(match_) => {
                // A match is handed on as the matrix of its arms, each as it is written — see `MatchCompiler::headed`. Elaboration compiles the patterns, where the scrutinee's type is known.
                let head = self.term(&match_.head)?;
                MatchCompiler::new(self).headed(
                    &match_.head,
                    head,
                    &match_.arms,
                    MatchCompiler::term,
                )?
            }
            // A match with no head is the match of no columns — see `MatchCompiler::headless`.
            Subterm::HeadlessMatch(headless) => {
                MatchCompiler::new(self).headless(headless, MatchCompiler::term)?
            }
            // A `let` block: each statement is in scope for the statements after it and the tail, and not for itself ([`Self::lower_binding`]).
            Subterm::Let(let_) => self.lower_let(&let_.bindings, &let_.tail)?,
            // An annotation's expression is checked at its own expected type. A bang there still needs a monadic expectation; it never floats into the value whose annotation it is.
            Subterm::Bang(_) => self.region(&Term::from(term.clone()))?,
        })
    }

    /// An error at `term`'s span, where `term` has one and the error is not already placed — the counterpart of the stamping `region` and `collect` perform on the term they return. Without it only [`Self::term`] would place its errors, and a refusal the matrix compiler raises while lowering a `match` in a value body — every arm-shape error it has — would reach the reader with no location at all.
    pub fn located(error: Error, term: &Term) -> Error {
        match term.span() {
            Some(span) => error.at(span.clone()),
            None => error,
        }
    }

    /// Desugars `term` as a single **region**. A region is a stretch of a value body that shares one continuation; each `!` in it hoists to the top of the region, never past a boundary (lambda body, match arm). Boundaries re-root a region. Every hoisted action is sequenced through `/std/ops/Monad/bind` — see `wrap`.
    ///
    /// Span stamping happens here for the reason [`Self::collect`] states, and for the arms that are not spines: `Let`, `Match`, `HeadlessMatch` and `Func` each *rebuild* their node below, so unstamped, a value body rooted at a whole-term form would reach elaboration with no span — its errors unlocated, and the `test` declaration's recorded body empty, since the runner slices that body from this very span. [`Context::placed`] is innermost-wins, so the spine arm keeps the one [`Self::collect`] already stamped.
    pub fn region(&self, term: &Term) -> Result<Lowered, Error> {
        let lowered =
            recurse(|| self.region_root(term)).map_err(|error| Self::located(error, term))?;

        Ok(match term.span() {
            Some(span) => self.context.placed(span, lowered),
            None => lowered,
        })
    }

    fn region_root(&self, term: &Term) -> Result<Lowered, Error> {
        match term.as_subterm() {
            // A `let`'s bound expression evaluates in place (its bangs hoist to this region); the tail continues the same region (a bang there hoists after `x` is bound, not above the `let`).
            Subterm::Let(let_) => self.lower_let_region(&let_.bindings, &let_.tail),
            // The scrutinee evaluates before branching (its bangs hoist here); each arm is its own region (branch-local effects).
            Subterm::Match(match_) => {
                let mut binds = Vec::new();
                let match_term = MatchCompiler::new(self).match_region(match_, &mut binds)?;
                self.wrap(binds, match_term)
            }
            // No scrutinee runs ahead of the arms, so nothing hoists: each guard and each arm is its own region.
            Subterm::HeadlessMatch(headless) => MatchCompiler::new(self).headless_region(headless),
            // A lambda re-roots the region.
            Subterm::Func(func) => {
                self.abstract_value(&func.params, &self.mint_params(&func.params), &func.body)
            }
            // Spine forms (atomic / apply / tuple / proj): collect bangs in left-to-right evaluation order, then wrap.
            _ => {
                let mut binds = Vec::new();
                let body = self.collect(term, &mut binds)?;
                self.wrap(binds, body)
            }
        }
    }

    /// Closes a run of value bindings and its tail as one sequencing region. Nested blocks use the same collector, so the position of a statement cannot introduce a region.
    pub fn lower_let_region(&self, bindings: &[LetBinding], tail: &Term) -> Result<Lowered, Error> {
        let mut frames = Vec::new();
        let value = self.collect_let(bindings, tail, &mut frames, true)?;
        self.wrap(frames, value)
    }

    /// A block in a type keeps each initializer in place; written functions inside it lower their bodies as value regions.
    fn lower_let(&self, bindings: &[LetBinding], tail: &Term) -> Result<Lowered, Error> {
        let mut frames = Vec::new();
        let value = self.collect_let(bindings, tail, &mut frames, false)?;
        self.wrap(frames, value)
    }

    /// Reads a flat block under progressively extended lexical scope. Only the names stay on the scope stack; the frames hold the lowered context, so closing it needs neither source lookup nor one native stack frame per statement.
    ///
    /// A `let` standing as the tail continues the block: `let x = a; (let y = x; t)` is `let x = a; let y = x; t` written in parentheses, and read as one block it is closed once. Lowered as a block of its own, the tail would be merged into this one, every binding in it shifted past this block's binders, once for each block around it.
    fn collect_let(
        &self,
        bindings: &[LetBinding],
        tail: &Term,
        frames: &mut Vec<RegionFrame>,
        region: bool,
    ) -> Result<Lowered, Error> {
        let mark = self.scope.borrow().len();
        let missed = self.missed.borrow().len();
        let lowered = (|| {
            let (mut bindings, mut tail) = (bindings, tail);
            loop {
                for binding in bindings {
                    let lowered = self.lower_binding(binding, |term, frames| match region {
                        true => self.collect(term, frames),
                        false => self.term(term),
                    })?;
                    self.note_below(missed, &lowered);
                    frames.extend(lowered.frames);
                    self.scope.borrow_mut().extend(lowered.binders);
                }
                let Subterm::Let(inner) = tail.as_subterm() else {
                    break;
                };
                (bindings, tail) = (&inner.bindings, &inner.tail);
            }
            match region {
                true => self.collect(tail, frames),
                false => self.term(tail),
            }
        })();
        self.scope.borrow_mut().truncate(mark);
        lowered
    }

    /// Where `binding`, a statement of a block, binds a name that nothing answered since the block began, `since` being how many had been missed by then, say of that name that it is bound below.
    fn note_below(&self, since: usize, binding: &LoweredBinding) {
        for (name, missed) in &self.missed.borrow()[since..] {
            let bound = |(label, _): &Binder| label.as_ref() == Some(name);
            if binding.binders.iter().any(bound) {
                self.context.bound_below(missed, binding.function);
            }
        }
    }

    /// Reads one binding of a block: its actions and its pattern's bindings are the caller's region's, and the names it binds stand for nothing in its own type and value.
    fn lower_binding(
        &self,
        binding: &LetBinding,
        lower_value: impl Fn(&Term, &mut Vec<RegionFrame>) -> Result<Lowered, Error>,
    ) -> Result<LoweredBinding, Error> {
        let binders = self.mint_written(pattern_labels(&binding.binder), curios_core::Binds::Local);
        if let (Pattern::Binder(_) | Pattern::Wildcard(_), LetSignature::Value(_), [(_, binder)]) =
            (&binding.binder, &binding.signature, binders.as_slice())
        {
            self.unstated(*binder);
        }
        let function = match &binding.signature {
            LetSignature::Stated(DefSignature::Name { body, .. }) | LetSignature::Value(body) => {
                matches!(&**body, Subterm::Func(_))
            }
            LetSignature::Stated(DefSignature::Func(_)) | LetSignature::Lambda(_) => true,
        };
        let mut frames = Vec::new();
        let (type_, value) = self.context.with_sorts(SortSite::Local, || {
            self.binding(&binders, &binding.binder, function, || {
                match &binding.signature {
                    LetSignature::Stated(written) => {
                        let signature = self.signature(written);
                        let value = self
                            .signature_value(&signature, |body| lower_value(body, &mut frames))?;
                        Ok((self.signature_type(&signature, None)?, value))
                    }
                    // A type left out is its value's to give, a hole the elaborator fills.
                    LetSignature::Value(body) => {
                        let value = lower_value(body, &mut frames)?;
                        Ok((self.context.hole(), value))
                    }
                    LetSignature::Lambda(function) => {
                        let lambda = Subterm::Func(function.clone()).into();
                        let value = lower_value(&lambda, &mut frames)?;
                        Ok((self.context.hole(), value))
                    }
                }
            })
        })?;
        // A value that hoists a `!` runs an action where the `let` stands, which a `_` keeps; one that hoists none only binds.
        if !frames
            .iter()
            .any(|frame| matches!(frame, RegionFrame::Bang { .. }))
        {
            self.note_let(binding, &binders, &value);
        }
        self.pattern_frames(
            &binding.binder,
            &mut binders.iter(),
            type_,
            value,
            &mut frames,
        )?;

        Ok(LoweredBinding {
            binders,
            function,
            frames,
        })
    }

    /// Walks a non-boundary expression, elaborating to core and accumulating each `Bang` into `binds` (in evaluation order) replaced by a fresh variable. Function bodies and branch arms begin regions; ordinary `let` blocks contribute their lexical frames, and match scrutinees contribute their actions, to the enclosing context.
    ///
    /// Span stamping happens here rather than inside the walk for the same reason [`Self::term`] stamps at its own boundary: every spine arm *rebuilds* its node (`apply_marked`, `proj`, `infix`, …) instead of routing through `term`, so a node lowered in a value body would otherwise reach elaboration with no span and report its errors unlocated. [`Context::placed`] is innermost-wins, so the arms that do delegate — leaves through `term`, lambdas through `region` — keep the span they already carry.
    pub fn collect(&self, term: &Term, binds: &mut Vec<RegionFrame>) -> Result<Lowered, Error> {
        let lowered = recurse(|| self.collect_spine(term, binds))
            .map_err(|error| Self::located(error, term))?;
        Ok(match term.span() {
            Some(span) => self.context.placed(span, lowered),
            None => lowered,
        })
    }

    fn collect_spine(&self, term: &Term, binds: &mut Vec<RegionFrame>) -> Result<Lowered, Error> {
        Ok(match term.as_subterm() {
            Subterm::Bang(action) => {
                if let Some(conditional) = self.conditional.get() {
                    let refusal = conditional.refusal();
                    return Err(match term.span() {
                        Some(span) => refusal.at(span.clone()),
                        None => refusal,
                    });
                }
                // The action is itself desugared first, so its inner bangs evaluate before this one (left-to-right).
                let action = self.collect(action, binds)?;
                let binder = self.context.fresh_binder(None);
                let var = Lowered::var(curios_core::Var::free(binder));
                binds.push(RegionFrame::Bang {
                    binder,
                    action,
                    span: term.span().cloned(),
                });
                var
            }
            Subterm::Apply(apply) => Lowered::apply_marked(
                self.collect(&apply.head, binds)?,
                apply
                    .arguments
                    .iter()
                    .map(|argument| Ok((argument.plicity, self.collect(&argument.term, binds)?)))
                    .collect::<Result<Vec<_>, Error>>()?,
            ),
            Subterm::Tuple(tuple) => Lowered::tuple_named(
                tuple
                    .fields
                    .iter()
                    .map(|field| {
                        let value = field.desugared_value();
                        Ok((
                            field.label.as_ref().map(|label| label.to_string()),
                            self.collect(&value, binds)?,
                        ))
                    })
                    .collect::<Result<Vec<_>, Error>>()?,
            ),
            Subterm::Proj(proj) => {
                let head = self.collect(&proj.head, binds)?;
                match &proj.field {
                    Field::Index(index) => Lowered::proj_position(head, *index),
                    Field::Label(label) => Lowered::proj_label(head, self.field_label(label)),
                }
            }
            // A struct literal's entry values hoist their bangs into this region, exactly like a tuple's fields. Its head is a type, which has no region to hoist into.
            Subterm::StructLit(lit) => {
                let head = self.resolve_nominal(&lit.head)?;
                let spread = match &lit.spread {
                    Some(base) => Some(self.collect(base, binds)?),
                    None => None,
                };
                let entries = lit
                    .entries
                    .iter()
                    .map(|entry| match entry {
                        StructLitEntry::Field(field) => {
                            let value = field.desugared_value();
                            Ok((
                                StructEntry::Field(self.literal_label(field)),
                                self.collect(&value, binds)?,
                            ))
                        }
                        StructLitEntry::Implicit(field) => {
                            let value = field.desugared_value();
                            Ok((
                                StructEntry::Implicit(self.literal_label(field)),
                                self.collect(&value, binds)?,
                            ))
                        }
                        StructLitEntry::Use(term) => {
                            Ok((StructEntry::Use, self.collect(term, binds)?))
                        }
                    })
                    .collect::<Result<Vec<_>, Error>>()?;

                self.struct_literal(lit, term.span(), head, spread, entries)?
            }
            // An infix operator's operands hoist their bangs into this region, exactly like an application's arguments, save a second operand its first may settle the operator ahead of, which holds none.
            Subterm::Infix(infix) => {
                let op = infix.op;
                let left = self.collect(&infix.left, binds)?;
                let right = match op.settled_by() {
                    Some(settles) => self.read_where(Conditional::After { op, settles }, || {
                        self.collect(&infix.right, binds)
                    })?,
                    None => self.collect(&infix.right, binds)?,
                };

                Lowered::infix(op, left, right)
            }
            // An `List` literal's elements and spread operands hoist their bangs into this region, like an application's arguments.
            Subterm::Literal(Literal::List(entries)) => Lowered::intrinsic(
                self.lower_list_literal(term.span(), entries, |term| self.collect(term, binds))?,
            ),
            // A `Bytes` literal's spread operands hoist likewise (a spread-free literal has no subterms and lowers unchanged).
            Subterm::Literal(Literal::Bytes(segments)) => {
                Lowered::intrinsic(Self::lower_bytes_literal(segments, |term| {
                    self.collect(term, binds)
                })?)
            }
            // A `let`/`match` sub-expression hoists its bound-expression / scrutinee bangs into the enclosing region (this `binds`).
            Subterm::Let(let_) => self.build_let(let_, binds)?,
            Subterm::Match(match_) => MatchCompiler::new(self).match_region(match_, binds)?,
            // A match with no head has nothing to hoist.
            Subterm::HeadlessMatch(headless) => {
                MatchCompiler::new(self).headless_region(headless)?
            }
            // A lambda is a value and hoists nothing outward, so it desugars as its own region.
            Subterm::Func(_) => self.region(term)?,
            // Leaves elaborate normally, including the components of type expressions at their own expectations.
            _ => self.term(term)?,
        })
    }

    /// A nested block contributes the context its actions need to the enclosing region. Pure bindings after its last action stay inside the expression: in particular, a proof bound in an argument must remain in that argument.
    pub fn build_let(&self, let_: &Let, binds: &mut Vec<RegionFrame>) -> Result<Lowered, Error> {
        let mut frames = Vec::new();
        let body = self.collect_let(&let_.bindings, &let_.tail, &mut frames, true)?;
        let past = frames
            .iter()
            .rposition(|frame| matches!(frame, RegionFrame::Bang { .. }))
            .map_or(0, |index| index + 1);
        let local = frames.split_off(past);
        binds.extend(frames);
        self.wrap(local, body)
    }

    /// Lowers a function's parameters into core slots, each its mark, its binder and its domain. A plain-name parameter binds its name directly, unchanged; an un-annotated parameter takes a fresh metavar domain. A compound pattern's core binder is a fresh synthetic name, and the (already lowered) `body` is wrapped in what takes it apart ([`Self::destructured`]).
    ///
    /// Each annotation sees the *preceding* parameters' binders, exactly as a dependent Π-type's domains do (the `Subterm::FuncType` arm), so a lambda may be written `(s, t, q : Eq()(s, t)) => …`. That is why the walk runs in declaration order under a progressively-extended scope: `Telescope::build` captures each earlier binder in every later domain, so the core side needs nothing further. A compound pattern binds no leaf name at the core binder, so a later annotation naming one of its leaves is wrapped as the body is, in what binds them.
    ///
    /// The chains wrap body and domains alike in reverse, so each pattern's chain wraps *before* an earlier pattern's chain wraps that, giving declaration-order nesting.
    pub fn lower_func_params(
        &self,
        params: &[FuncParam],
        binders: &[Binder],
        body: Lowered,
    ) -> Result<(LoweredParams, Lowered), Error> {
        let mut lowered = Vec::with_capacity(params.len());
        // The binders already minted for the leaves, consumed in the same pre-order `pattern_labels` produced them, plus the field-`let` chains that put the compound patterns in scope — both advance with the walk.
        let mut seen = 0;
        let mut chains: Vec<(Compound, curios_core::Free, &[Binder])> = Vec::new();
        let mut shapes: Vec<(Compound, curios_core::Free)> = Vec::new();

        let mut prefixes = self.prefixes(binders);
        for param in params {
            let FuncParam {
                plicity,
                pattern,
                annotation,
            } = param;
            let domain = match annotation {
                Some(annotation) => {
                    let annotation = prefixes.under(seen, || self.input_type(annotation))?;
                    if let Pattern::Binder(_) | Pattern::Wildcard(_) = pattern {
                        self.stated(binders[seen].1, &annotation);
                    }
                    self.wrap_pattern_chains(&chains, annotation)?
                }
                None => self.context.hole(),
            };
            // The mark applies to the outer function slot the parameter occupies, whatever the pattern shape: a compound pattern's fresh core binder still claims a slot of the written plicity.
            let leaves = &binders[seen..seen + pattern_labels(pattern).len()];
            match Compound::of(pattern) {
                None => lowered.push((*plicity, self.placed(leaves[0].1), domain)),
                Some(compound) => {
                    let synthetic = self.context.fresh_binder(None);
                    // A structure's held arm holds its shape as it binds its leaves; a tuple's chain reads fields a held shape outside it stands for.
                    if let Compound::Tuple { .. } = compound {
                        shapes.push((compound, synthetic));
                    }
                    chains.push((compound, synthetic, leaves));
                    lowered.push((*plicity, self.placed(synthetic), domain));
                }
            }
            seen += leaves.len();
        }
        // The chains below are lowered outside the parameters' scope, as the body they wrap was.
        drop(prefixes);

        let body = chains
            .iter()
            .rev()
            .try_fold(body, |tail, (compound, synthetic, leaves)| {
                self.destructured(*compound, synthetic, leaves, tail)
            })?;
        // Each tuple pattern's shape is held once, around the body its parameter stands over: an annotation that reads its fields is under the same parameter.
        let body = shapes
            .iter()
            .rev()
            .try_fold(body, |tail, (compound, synthetic)| {
                self.held_to_shape(*compound, synthetic, tail)
            })?;

        Ok((lowered, body))
    }

    /// Wraps a parameter annotation in what puts every preceding compound pattern's leaves in scope ([`Self::destructured`]), outermost first. Only a pattern whose leaf the annotation actually mentions is wrapped — every other domain keeps its written shape, so projections off an unrelated tuple parameter never show up in its error messages. (The *body* is wrapped unconditionally: it is the chain's original consumer and its shape is settled.)
    fn wrap_pattern_chains(
        &self,
        chains: &[(Compound, curios_core::Free, &[Binder])],
        annotation: Lowered,
    ) -> Result<Lowered, Error> {
        chains
            .iter()
            .rev()
            .try_fold(annotation, |tail, (compound, synthetic, leaves)| {
                // A leaf is mentioned iff one of the identities this chain binds occurs free — an exact test, where matching by spelling could only ever approximate one.
                match leaves.iter().any(|(_, id)| tail.mentions_free(id)) {
                    true => self.destructured(*compound, synthetic, leaves, tail),
                    false => Ok(tail),
                }
            })
    }

    /// The place a `_` written as `blank` takes among the declaration's written binders, as a candidate no binder stands for: what a match pattern's `_` holds ([`curios_surface::WrittenPlace`]). `None` for one written nowhere.
    pub fn wildcard_place(&self, blank: &Blank) -> Option<u32> {
        let span = blank.span.clone()?;
        let place = self.candidates.borrow_mut().written(Candidate {
            name: None,
            ids: Vec::new(),
            span,
            linted: true,
            binds: curios_core::Binds::Local,
            untyped: false,
            alternative: self.alternating.get(),
        });

        Some(ordinal(place))
    }

    /// One pattern-leaf binder: its written spelling and the identity it lowers to.
    pub fn pattern_binder(&self, name: &Label) -> Binder {
        self.mint_written(
            [(Some(name.to_string()), name.span().cloned())],
            curios_core::Binds::Local,
        )
        .remove(0)
    }

    /// A lowered struct literal under the head it was written with. A bare head leaves the parameters to elaboration. An applied one is the type former applied as any call applies it — marks, omitted hidden arguments, `?` holes and a list with nothing written included — so it lowers as that application and the literal is stated at it, rather than the literal carrying a second argument list with rules of its own. The former is the head as it was written, and holds where. The application stands where the literal does, `span`, so a proof it asks for and nothing gives is refused there.
    fn headed(
        &self,
        lit: &StructLit,
        span: Option<&Span>,
        literal: Lowered,
    ) -> Result<Lowered, Error> {
        let Some(params) = &lit.params else {
            return Ok(literal);
        };

        let former: Term = Subterm::Name(lit.head.clone()).into();
        let former = match lit.head.span() {
            Some(span) => former.with_span(span.clone()),
            None => former,
        };
        let applied: Term = Subterm::Apply(Apply {
            head: former,
            arguments: params.clone(),
        })
        .into();
        let applied = match span {
            Some(span) => applied.with_span(span.clone()),
            None => applied,
        };

        Ok(Lowered::ascribed(literal, self.term(&applied)?))
    }

    /// A nominal head's resolved name, or the binder the head lowers to where it names no structure. Only a global declares one, so a head resolving to a local or to nothing names none: lowering it to the root-level global its spelling names would let it capture an entry module's binding of that name, as [`Self::resolve_name`] records for a bare reference. A head that resolved to nothing is filed already; one that is a local is filed here, as a name that is in scope and names no structure.
    pub fn resolve_nominal(
        &self,
        name: &Name,
    ) -> Result<Result<curios_core::Global, curios_core::Free>, Error> {
        let resolved = match self.resolve_name(name)? {
            // A method names no structure, and its path is the head the elaborator refuses as one.
            Ok(found) => {
                let named = curios_core::Global::Authored(found.target());
                // No lowered term stands where the head is written, so its place is recorded beside what the declaration minted.
                if let Some(at) = name.span().and_then(|span| self.context.extent(span)) {
                    self.context.named(at, named);
                }
                return Ok(Ok(named));
            }
            Err(binder) => binder,
        };
        if self.context.is_unbound(&resolved) {
            return Ok(Err(resolved));
        }

        Ok(Err(self.unbound_here(
            &name.join(),
            name.head(),
            curios_core::Sought::Structure,
        )))
    }

    /// The struct literal `lit` under the head it was written with, over its lowered `spread` and `entries`. A head that names no structure refuses the declaration it is written in and no other, as any name that resolves to nothing does: the literal lowers to the binder its head does, its spread and entries lowered for what they report and left out.
    fn struct_literal(
        &self,
        lit: &StructLit,
        span: Option<&Span>,
        head: Result<curios_core::Global, curios_core::Free>,
        spread: Option<Lowered>,
        entries: Vec<(StructEntry, Lowered)>,
    ) -> Result<Lowered, Error> {
        match head {
            Ok(head) => self.headed(
                lit,
                span,
                Lowered::struct_written(head, Vec::<Lowered>::new(), spread, entries),
            ),
            Err(unbound) => Ok(Lowered::var(curios_core::Var::free(unbound))),
        }
    }

    /// The field's label `label` as Core holds it, where it was written: what elaboration records the field it names under.
    pub fn field_label(&self, label: &Label) -> FieldLabel {
        FieldLabel {
            text: label.to_string(),
            at: self.written_at(label),
        }
    }

    /// Where the word `word` was written, as Core holds a word's place.
    pub fn written_at(&self, word: &Label) -> WrittenAt {
        WrittenAt(word.span().and_then(|span| self.context.extent(span)))
    }

    /// What an entry of a structure says of the field it is written for: the label it states, or the name its value or its pattern is where it is one alone.
    fn entry_label(&self, stated: Option<&Label>, bare: Option<FieldLabel>) -> EntryLabel {
        match (stated, bare) {
            (Some(label), _) => EntryLabel::Stated(self.field_label(label)),
            (None, Some(name)) => EntryLabel::Bare(name),
            (None, None) => EntryLabel::Absent,
        }
    }

    /// What a structure pattern's entry says of the field it is written for ([`Self::entry_label`]), `name` being the name its pattern is, where it is one alone. Under no label of its own that name is the field's too, which is noted: where nothing reads it, the entry is what goes.
    pub fn pattern_label(&self, stated: Option<&Label>, name: Option<&Label>) -> EntryLabel {
        if let (None, Some(span)) = (stated, name.and_then(Label::span)) {
            self.fields.borrow_mut().insert(span.clone());
        }

        self.entry_label(stated, name.map(|name| self.field_label(name)))
    }

    /// What a literal's entry `field` says of the field it fills ([`Self::entry_label`]).
    fn literal_label(&self, field: &TupleField) -> EntryLabel {
        self.entry_label(
            field.label.as_ref(),
            field.value.bare_name().map(|name| FieldLabel {
                text: name.last().to_string(),
                at: WrittenAt(name.span().and_then(|span| self.context.extent(span))),
            }),
        )
    }

    /// The binder the bare name `label`, written as `written`, lowers to where it resolved to nothing this lowerer may read it as, sought as `sought`, filed with why ([`Context::unbound_bare`]): the binders in scope here and the bindings of the module's scope are what the nearest name is chosen among.
    fn unbound_here(
        &self,
        written: &str,
        label: &str,
        sought: curios_core::Sought,
    ) -> curios_core::Free {
        let scope = self.scope.borrow();
        let locals = scope.names();
        let binder = self.context.unbound_bare(written, label, sought, locals);
        // A structure's head is no binding of a block.
        if sought == curios_core::Sought::Binding {
            self.missed.borrow_mut().push((label.to_string(), binder));
        }

        binder
    }

    /// Resolves a pattern's nominal checks while its source scope still stands, and records the bindings its projections introduce in evaluation order.
    fn pattern_frames<'i>(
        &self,
        pattern: &Pattern,
        binders: &mut impl Iterator<Item = &'i Binder>,
        type_: Lowered,
        value: Lowered,
        frames: &mut Vec<RegionFrame>,
    ) -> Result<(), Error> {
        recurse(|| {
            match Compound::of(pattern) {
                None => {
                    let (_, binder) = binders.next().expect("one mint per written leaf");
                    frames.push(RegionFrame::Let {
                        binder: *binder,
                        type_,
                        value,
                    });
                }
                Some(compound) => {
                    let binder = self.context.fresh_binder(None);
                    frames.push(RegionFrame::Let {
                        binder,
                        type_,
                        value,
                    });
                    frames.push(self.held_frame(compound, binder, binders)?);
                    // A structure's shape and a constructor's case are held by the arm that takes the value apart, which binds their leaves; a tuple's fields are bound here.
                    if let Compound::Tuple { tuple, .. } = compound {
                        self.pattern_field_frames(&tuple.fields, binder, binders, frames)?;
                    }
                }
            }
            Ok(())
        })
    }

    /// What holds `binder` to the shape the compound `pattern` writes. A struct pattern is held to the structure its head names by an arm that takes it apart, binding each of its leaves as an arm's — the next of `leaves`, in the pre-order [`pattern_labels`] lists them — so its fields meet the structure's by their names and marks where the structure is known, as a literal's entries do. A tuple pattern is held to a tuple of as many fields, each field a `_` the projections after it read, and takes none of `leaves`.
    fn held_frame<'i>(
        &self,
        compound: Compound<'_>,
        binder: curios_core::Free,
        leaves: &mut impl Iterator<Item = &'i Binder>,
    ) -> Result<RegionFrame, Error> {
        let mut bound = Vec::new();
        let (pattern, span) = match compound {
            Compound::Held { pattern, head } => (
                self.held_pattern(pattern, leaves, &mut bound)?,
                head.cloned(),
            ),
            Compound::Tuple {
                pattern,
                tuple: TuplePattern { fields, .. },
            } => {
                let held = LoweredPattern::Tuple(
                    fields
                        .iter()
                        .map(|field| {
                            (
                                field.label.as_ref().map(|label| self.field_label(label)),
                                Subpattern::from(LoweredPattern::WILDCARD),
                            )
                        })
                        .collect(),
                );
                (held, pattern_span(pattern))
            }
        };
        Ok(RegionFrame::Held {
            binder,
            pattern,
            span,
            bound,
        })
    }

    /// The pattern a held arm's row writes for `pattern`: each binder the next of `leaves`, pushed onto `bound` in the order the arm binds it, a tuple's fields under their labels, and a structure's under their marks and what they are written under ([`Self::entry_label`]), its head resolved while the source scope stands.
    fn held_pattern<'i>(
        &self,
        pattern: &Pattern,
        leaves: &mut impl Iterator<Item = &'i Binder>,
        bound: &mut Vec<curios_core::Free>,
    ) -> Result<LoweredPattern, Error> {
        recurse(|| {
            Ok(match pattern {
                // A `_` holds the leaf it stands at, which nothing reads.
                Pattern::Binder(_) | Pattern::Wildcard(_) => {
                    let (_, leaf) = leaves.next().expect("one mint per written leaf");
                    bound.push(*leaf);
                    LoweredPattern::Binder
                }
                Pattern::Tuple(TuplePattern { fields, .. }) => LoweredPattern::Tuple(
                    fields
                        .iter()
                        .map(|field| {
                            Ok((
                                field.label.as_ref().map(|label| self.field_label(label)),
                                Subpattern::from(self.held_pattern(&field.value, leaves, bound)?),
                            ))
                        })
                        .collect::<Result<_, Error>>()?,
                ),
                Pattern::Struct(StructPattern { head, fields }) => LoweredPattern::Struct {
                    head: head.join(),
                    structure: match self.resolve_nominal(head)? {
                        Ok(structure) => curios_core::Mention::Declaration(structure),
                        Err(unbound) => curios_core::Mention::Local(unbound),
                    },
                    fields: fields
                        .iter()
                        .map(|(plicity, field)| {
                            let bare: Option<&Label> = match &*field.value {
                                Pattern::Binder(name) => Some(name),
                                _ => None,
                            };

                            Ok((
                                *plicity,
                                self.pattern_label(field.label.as_ref(), bare),
                                Subpattern::from(self.held_pattern(&field.value, leaves, bound)?),
                            ))
                        })
                        .collect::<Result<_, Error>>()?,
                },
                Pattern::Variant(VariantPattern { tag, args }) => LoweredPattern::Variant {
                    tag: curios_core::Atom::from(tag.as_str()),
                    at: self.written_at(tag),
                    args: args
                        .iter()
                        .map(|(plicity, arg)| {
                            Ok((
                                *plicity,
                                Subpattern::from(self.held_pattern(arg, leaves, bound)?),
                            ))
                        })
                        .collect::<Result<_, Error>>()?,
                },
            })
        })
    }

    /// `tail` under the leaves of the compound parameter `pattern` over `synthetic`, each under its already-minted identity: a tuple's projected by the chain of `let`s that reads its fields, and a structure's bound by the held arm that takes it apart.
    fn destructured(
        &self,
        compound: Compound<'_>,
        synthetic: &curios_core::Free,
        leaves: &[Binder],
        tail: Lowered,
    ) -> Result<Lowered, Error> {
        match compound {
            Compound::Tuple { tuple, .. } => {
                self.lower_pattern_fields(&tuple.fields, synthetic, leaves, tail)
            }
            Compound::Held { .. } => self.wrap(
                vec![self.held_frame(compound, *synthetic, &mut leaves.iter())?],
                tail,
            ),
        }
    }

    /// Holds the scrutinee to the tuple its compound pattern writes, using the same resolved check as the region's lexical frames.
    fn held_to_shape(
        &self,
        compound: Compound<'_>,
        binder: &curios_core::Free,
        tail: Lowered,
    ) -> Result<Lowered, Error> {
        self.wrap(
            vec![self.held_frame(compound, *binder, &mut std::iter::empty())?],
            tail,
        )
    }

    /// Projects the leaves of a compound parameter pattern under its already-minted identities.
    pub fn lower_pattern_fields(
        &self,
        fields: &[PatternField],
        scrutinee: &curios_core::Free,
        leaves: &[Binder],
        tail: Lowered,
    ) -> Result<Lowered, Error> {
        let mut frames = Vec::new();
        self.pattern_field_frames(fields, *scrutinee, &mut leaves.iter(), &mut frames)?;
        self.wrap(frames, tail)
    }

    fn pattern_field_frames<'i>(
        &self,
        fields: &[PatternField],
        scrutinee: curios_core::Free,
        binders: &mut impl Iterator<Item = &'i Binder>,
        frames: &mut Vec<RegionFrame>,
    ) -> Result<(), Error> {
        for (index, field) in fields.iter().enumerate() {
            let value = Lowered::var(curios_core::Var::free(scrutinee));
            let value = match &field.label {
                Some(label) => Lowered::proj_label(value, self.field_label(label)),
                None => Lowered::proj_position(value, index),
            };
            let value = match pattern_span(&field.value) {
                Some(span) => self.context.placed(&span, value),
                None => value,
            };
            let type_ = self.context.hole();
            self.pattern_frames(&field.value, binders, type_, value, frames)?;
        }
        Ok(())
    }

    /// Closes the ordered context without re-reading source names. Ordinary bindings are batched into a flat block; a bang closes its following frames into a continuation, keeping the written bang's span on the resulting transient.
    pub fn wrap(&self, frames: Vec<RegionFrame>, mut body: Lowered) -> Result<Lowered, Error> {
        let mut bindings = Vec::new();
        let flush = |bindings: &mut Vec<_>, body| {
            bindings.reverse();
            Lowered::let_block(std::mem::take(bindings), body)
        };
        // Each frame but an ordinary binding closes the bindings gathered before it, then itself.
        for frame in frames.into_iter().rev() {
            body = match frame {
                RegionFrame::Let {
                    binder,
                    type_,
                    value,
                } => {
                    bindings.push((self.placed(binder), type_, value));
                    continue;
                }
                RegionFrame::Bang {
                    binder,
                    action,
                    span,
                } => {
                    let body = flush(&mut bindings, body);
                    let domain = self.context.hole();
                    let continuation = Lowered::func([(self.placed(binder), domain)], body);
                    let bang = Lowered::bang(action, continuation);
                    match span {
                        Some(span) => self.context.placed(&span, bang),
                        None => bang,
                    }
                }
                RegionFrame::Held {
                    binder,
                    pattern,
                    span,
                    bound,
                } => {
                    let body = flush(&mut bindings, body);
                    let bound = bound
                        .iter()
                        .map(|binder| self.placed(*binder))
                        .collect::<Vec<_>>();
                    let held = Lowered::matrix(Matrix {
                        head: Lowered::var(curios_core::Var::free(binder)),
                        arms: vec![Arm {
                            alternatives: vec![Row::new(
                                pattern,
                                Vec::new(),
                                curios_core::Scope::close(
                                    curios_core::Many(bound.len()),
                                    &bound.iter().collect::<Vec<_>>(),
                                    body,
                                ),
                                WrittenAt(span.as_ref().and_then(|span| self.context.extent(span))),
                            )],
                        }],
                    });
                    match span {
                        Some(span) => self.context.placed(&span, held),
                        None => held,
                    }
                }
            };
        }
        Ok(flush(&mut bindings, body))
    }

    /// A list literal's element-type slot: an implicit the literal cannot name, minted fresh and solved by elaboration, bidirectionally from the expected type when checking and from the elements otherwise. It is placed at the literal, which is the written term a report that nothing solved it is about.
    fn element_type(&self, span: Option<&Span>) -> Lowered {
        let hole = self.context.hole();
        match span {
            Some(span) => self.context.placed(span, hole),
            None => hole,
        }
    }

    /// Flush the pending elements onto `operands`, `last` where no entry follows them.
    ///
    /// A literal reads right-nested, as a concatenation computes on its first operand: `[..acc, x, ..xs]` is `acc ++ ([x] ++ xs)`, so a run between two operands is an operand of its own, a `List` chunk however many elements it holds. A single element that ends the literal after an operand is an *append* onto that operand, `[..acc, x]`, which is `acc ++ [x]` by the append's own step: the surface wrote one generator, and `ListAppend` is what one generator is. The packed side reads alike, `0x[..acc, y]` being a `BytesAppend`.
    fn flush_list_run(
        &self,
        span: Option<&Span>,
        operands: &mut Vec<Lowered>,
        run: &mut Vec<Lowered>,
        last: bool,
    ) {
        let element = || self.element_type(span);

        match (run.len(), operands.last()) {
            (0, _) => {}
            (1, Some(_)) if last => {
                let base = operands.pop().expect("the operand just matched");
                let elem = run.pop().expect("the run just measured one");
                operands.push(Lowered::intrinsic(curios_core::Intrinsic::ListAppend {
                    element: element(),
                    list: base,
                    item: elem,
                }));
            }
            _ => operands.push(Lowered::intrinsic(curios_core::Intrinsic::List {
                element: element(),
                items: std::mem::take(run).into(),
            })),
        }
    }

    /// Lowers a list literal's entries. A spread-free literal lowers to a plain `List`, `[]` included. With spreads, elements join the literal through [`Self::flush_list_run`] and the whole becomes an n-ary `ListConcat`; its element-type slot is a fresh metavar (an implicit the literal cannot name), solved by elaboration — bidirectionally from the expected type when checking (see the `ListConcat` case in `curios_elab`'s `elaborate_intrinsic`). `lower` is the per-term lowering — [`Self::term`] on the plain path, the bang-collector on the region path — so both share this grouping.
    pub fn lower_list_literal(
        &self,
        span: Option<&Span>,
        entries: &[ListEntry],
        mut lower: impl FnMut(&Term) -> Result<Lowered, Error>,
    ) -> Result<curios_core::Intrinsic<Lowered>, Error> {
        let element = || self.element_type(span);

        let mut operands = Vec::new();
        let mut run = Vec::new();

        for entry in entries {
            match entry {
                ListEntry::Elem(term) => run.push(lower(term)?),
                ListEntry::Spread(term) => {
                    self.flush_list_run(span, &mut operands, &mut run, false);
                    operands.push(lower(term)?);
                }
            }
        }

        if operands.is_empty() {
            return Ok(curios_core::Intrinsic::List {
                element: element(),
                items: run.into(),
            });
        }

        self.flush_list_run(span, &mut operands, &mut run, true);

        match operands.len() {
            // A lone list-shaped operand is the value itself; the concatenation would only be normalised away. Only the family the literal builds may collapse: any other lone operand keeps its wrapper, which is what makes elaboration check a spread (`[..b]`) against a list type instead of adopting the operand's own — `[..true]` would collapse to `true` and typecheck as `Bool`.
            1 => match &*operands[0] {
                Node::Core(curios_core::Subterm::Intrinsic(
                    intrinsic @ (curios_core::Intrinsic::List { .. }
                    | curios_core::Intrinsic::ListAppend { .. }
                    | curios_core::Intrinsic::ListConcat { .. }),
                )) => Ok(intrinsic.clone()),
                _ => Ok(curios_core::Intrinsic::ListConcat {
                    element: element(),
                    operands,
                }),
            },
            _ => Ok(curios_core::Intrinsic::ListConcat {
                element: element(),
                operands,
            }),
        }
    }

    /// The byte a constant entry spells, which joins the literal's packed run. The parser hands every entry over as a term, so a constant is told from a computed one here: left as an atom, each would be an append where the run is one packed value. Conversion reads a concrete appended atom as the generator it is (`curios_core`'s `peel_sequence`), so the two are one value either way: this is compaction, not meaning.
    ///
    /// A written sign excludes `Byte` (see `language.md`), and a magnitude past `255` is a type error elaboration should report against the expected element type rather than one this fold silently truncates; both stay atoms.
    fn bytes_constant_atom(term: &Term) -> Option<u8> {
        match term.as_subterm() {
            Subterm::Intrinsic(Intrinsic::Byte(byte)) => Some(*byte),
            Subterm::NumLit(NumLit {
                value: Numeral::Natural(natural),
                ..
            }) => u8::try_from(natural).ok(),
            // A character-spelled atom folds as its code point when it fits the byte; past that it stays an atom term and elaboration refuses the range exactly as for a numeral.
            Subterm::ProofLiteral(ProofLiteral::Char(character)) => {
                u8::try_from(u32::from(character.value)).ok()
            }
            _ => None,
        }
    }

    /// The `Bytes` sibling of [`Self::lower_list_literal`]: a constant literal lowers to one packed value, and atom and spread segments splice into an n-ary `BytesConcat` (the shared internal intrinsic has no element-type slot). Adjacent constant atoms — the values [`Self::bytes_constant_atom`] recognizes — fold into packed runs as they are met, so `0x[0x48, 0x69]` is the one packed value it is rather than a chain of appends.
    ///
    /// A non-constant atom is the free monoid's generator at a value lowering cannot know, so it lowers to a `BytesAppend` onto the atoms written before it since the last spread: `0x[0x48, b]` is one append rather than a two-operand concatenation, and adjacent atoms chain. A spread it appends onto only where it is the literal's last entry, `0x[..acc, b]` being the append it spells out; between two spreads the atoms are an operand of their own, as a list's elements are ([`Self::flush_list_run`]), so the literal reads right-nested, as a concatenation computes. Leading a literal it appends onto the empty packed value — the singleton spelling `curios_elab`'s packed-match refinement builds for a cons scrutinee, so `0x[h, ..t]` meets a refined goal without unfolding anything.
    pub fn lower_bytes_literal(
        segments: &[BytesSegment],
        mut lower: impl FnMut(&Term) -> Result<Lowered, Error>,
    ) -> Result<curios_core::Intrinsic<Lowered>, Error> {
        let flush = |operands: &mut Vec<Lowered>, run: &mut Vec<u8>| {
            if !run.is_empty() {
                let value = Binary::from_bytes(std::mem::take(run));
                operands.push(Lowered::intrinsic(curios_core::Intrinsic::Bytes(value)));
            }
        };

        let mut operands: Vec<Lowered> = Vec::new();
        let mut run: Vec<u8> = Vec::new();
        // Where the operands built of the atoms written since the last spread begin, and how many atoms those are: an atom appends onto such an operand and never onto a spread.
        let (mut group, mut atoms) = (0, 0);
        for segment in segments {
            match segment {
                BytesSegment::Atom(term) => {
                    atoms += 1;
                    if let Some(atom) = Self::bytes_constant_atom(term) {
                        run.push(atom);
                        continue;
                    }
                    flush(&mut operands, &mut run);
                    let base = match operands.len() > group {
                        true => operands.pop().expect("an operand of the atoms"),
                        false => Lowered::intrinsic(curios_core::Intrinsic::Bytes(Binary::empty())),
                    };
                    let atom = lower(term)?;
                    operands.push(Lowered::intrinsic(curios_core::Intrinsic::BytesAppend {
                        bytes: base,
                        element: atom,
                    }));
                }
                BytesSegment::Spread(term) => {
                    flush(&mut operands, &mut run);
                    operands.push(lower(term)?);
                    (group, atoms) = (operands.len(), 0);
                }
            }
        }

        // A literal of constants alone — the empty literal included — is the packed value itself.
        if operands.is_empty() {
            return Ok(curios_core::Intrinsic::Bytes(Binary::from_bytes(run)));
        }
        flush(&mut operands, &mut run);

        // A lone non-constant atom ending the literal after a spread appends onto the spread, `0x[..acc, b]`.
        if group > 0
            && atoms == 1
            && operands.len() == group + 1
            && let Node::Core(curios_core::Subterm::Intrinsic(
                curios_core::Intrinsic::BytesAppend { element, .. },
            )) = &*operands[group]
        {
            let element = element.clone();
            operands.pop();
            let base = operands.pop().expect("the spread before the atom");
            operands.push(Lowered::intrinsic(curios_core::Intrinsic::BytesAppend {
                bytes: base,
                element,
            }));
        }

        // A lone packed-shaped operand is the value itself; wrapping it in a concatenation only leaves reduction something to normalise away. Only that family may collapse: any other lone operand keeps its wrapper, which is what makes elaboration check a spread (`0x[..b]`) against the packed type instead of adopting the operand's own — `0x[..true]` would collapse to `true`.
        if operands.len() == 1
            && let Node::Core(curios_core::Subterm::Intrinsic(intrinsic)) = &*operands[0]
            && matches!(
                intrinsic,
                curios_core::Intrinsic::Bytes(_)
                    | curios_core::Intrinsic::BytesAppend { .. }
                    | curios_core::Intrinsic::BytesConcat { .. }
            )
        {
            return Ok(intrinsic.clone());
        }

        Ok(curios_core::Intrinsic::BytesConcat { operands })
    }

    /// Lowers a literal written at `span`, where its term has one.
    pub fn literal(
        &self,
        span: Option<&Span>,
        literal: &Literal,
    ) -> Result<curios_core::Intrinsic<Lowered>, Error> {
        Ok(match literal {
            Literal::Bool(b) => curios_core::Intrinsic::Bool(*b),
            Literal::Flt(flt) => curios_core::Intrinsic::Flt(flt.value),
            // Each segment is one byte or a spread of a whole `Bytes`.
            Literal::Bytes(segments) => {
                Self::lower_bytes_literal(segments, |term| self.term(term))?
            }
            Literal::List(entries) => {
                self.lower_list_literal(span, entries, |term| self.term(term))?
            }
        })
    }
}

/// A lowerer is one declaration's, and the declaration is done when its lowerer is dropped — which is where the decision every candidate waited on is made, so no lowering site can forget to make it. A lowering that failed reports too, harmlessly: the unit it belonged to reports its error and nothing else.
impl Drop for Lowerer<'_, '_> {
    fn drop(&mut self) {
        self.flush();
    }
}

/// The word a telescope's member binds, with where it is written, as [`Lowerer::mint_placed`] takes it: a `_` is kept where it stands and has no word, a member written as its type alone has neither, and a `use` member has no place, since resolution reaches it whether or not a later member names it.
pub fn telescope_label(plicity: Plicity, binder: Option<&Slot>) -> (Option<String>, Option<Span>) {
    match (plicity, binder) {
        (Plicity::Witness, binder) => (binder.and_then(Slot::label).map(ToString::to_string), None),
        (Plicity::Explicit | Plicity::Implicit, Some(Slot::Binder(binder))) => {
            (Some(binder.label.to_string()), binder.label.span().cloned())
        }
        (Plicity::Explicit | Plicity::Implicit, Some(Slot::Wildcard(blank))) => {
            (None, blank.span.clone())
        }
        (Plicity::Explicit | Plicity::Implicit, None) => (None, None),
    }
}

/// The binder names a parameter list introduces, each with where it was written — every leaf binder in each parameter's pattern, flattened, all in scope across the body. These shadow like-named module bindings; a `_` rides along with no name, and [`Lowerer::bound`] brings nothing into scope for it.
fn param_labels(params: &[FuncParam]) -> Vec<(Option<String>, Option<Span>)> {
    params
        .iter()
        .flat_map(|param| {
            let labels = pattern_labels(&param.pattern);
            // A `use` member has no binder to name, and resolution uses it whether or not the body does, so it is never a candidate.
            match param.plicity {
                Plicity::Witness => labels.into_iter().map(|(name, _)| (name, None)).collect(),
                _ => labels,
            }
        })
        .collect()
}

/// Every leaf in `pattern`, a binder by its name and `_` by none, with its span, in field order.
fn pattern_labels(pattern: &Pattern) -> Vec<(Option<String>, Option<Span>)> {
    let mut labels = Vec::new();
    collect_labels(pattern, &mut labels);
    labels
}

/// `pattern` where it is a constructor over names alone, each under no mark, and what its head and its names are ([`AppliedToNames`]).
fn applied_to_names(pattern: &Pattern) -> Option<AppliedToNames> {
    let Pattern::Variant(VariantPattern { tag, args }) = pattern else {
        return None;
    };
    let names = args
        .iter()
        .map(|(plicity, arg)| match (plicity, &**arg) {
            (Plicity::Explicit, Pattern::Binder(name)) => Some(name.to_string()),
            (Plicity::Explicit, Pattern::Wildcard(_)) => Some("_".to_string()),
            _ => None,
        })
        .collect::<Option<Vec<_>>>()?;

    Some(AppliedToNames {
        head: tag.to_string(),
        names,
    })
}

/// Pushes the leaves of `pattern` onto `labels`, the one list of the whole pattern: a list a level would copy each leaf once for every level above it.
fn collect_labels(pattern: &Pattern, labels: &mut Vec<(Option<String>, Option<Span>)>) {
    recurse(|| match pattern {
        Pattern::Binder(name) => labels.push((Some(name.to_string()), name.span().cloned())),
        Pattern::Wildcard(blank) => labels.push((None, blank.span.clone())),
        Pattern::Tuple(TuplePattern { fields, .. }) => {
            for field in fields {
                collect_labels(&field.value, labels);
            }
        }
        Pattern::Struct(StructPattern { fields, .. }) => {
            for (_, field) in fields {
                collect_labels(&field.value, labels);
            }
        }
        Pattern::Variant(VariantPattern { args, .. }) => {
            for (_, arg) in args {
                collect_labels(arg, labels);
            }
        }
    })
}

/// A pattern that takes its value apart, told from a binder once: a tuple, whose fields a chain projects, or a structure or a constructor, whose shape the arm holding it holds, beside where its head is written.
#[derive(Clone, Copy)]
enum Compound<'p> {
    Tuple {
        pattern: &'p Pattern,
        tuple: &'p TuplePattern,
    },
    Held {
        pattern: &'p Pattern,
        head: Option<&'p Span>,
    },
}

impl<'p> Compound<'p> {
    /// What `pattern` takes apart: `None` for a binder or `_`, which takes nothing apart.
    fn of(pattern: &'p Pattern) -> Option<Self> {
        match pattern {
            Pattern::Binder(_) | Pattern::Wildcard(_) => None,
            Pattern::Tuple(tuple) => Some(Self::Tuple { pattern, tuple }),
            Pattern::Struct(StructPattern { head, .. }) => Some(Self::Held {
                pattern,
                head: head.span(),
            }),
            Pattern::Variant(VariantPattern { tag, .. }) => Some(Self::Held {
                pattern,
                head: tag.span(),
            }),
        }
    }
}

/// Where `pattern` was written: a tuple's own span, its parentheses covered, a constructor's own word, and of a structure what its leaves record, from the first one's start to the last one's end, or its head where it writes none. A nest of tuples is asked at every level, so a tuple answers without reading what it holds.
fn pattern_span(pattern: &Pattern) -> Option<Span> {
    if let Pattern::Tuple(TuplePattern {
        span: Some(span), ..
    }) = pattern
    {
        return Some(span.clone());
    }
    if let Pattern::Variant(VariantPattern { tag, .. }) = pattern {
        return tag.span().cloned();
    }
    let spans = pattern_labels(pattern)
        .into_iter()
        .filter_map(|(_, span)| span)
        .collect::<Vec<_>>();
    match (spans.first(), spans.last()) {
        (Some(first), Some(last)) => Some(Span::new(first.source.clone(), first.start, last.end)),
        _ => match pattern {
            Pattern::Struct(StructPattern { head, .. }) => head.span().cloned(),
            _ => None,
        },
    }
}

/// The whole of `pattern` as it is written: what [`pattern_span`] gives, from the head where it is a structure's, whose leaves stand after it.
fn whole_pattern(pattern: &Pattern) -> Option<Span> {
    let leaves = pattern_span(pattern);
    let Pattern::Struct(StructPattern { head, .. }) = pattern else {
        return leaves;
    };
    let head = head.span()?;
    let end = leaves.map_or(head.end, |leaves| leaves.end);

    Some(Span::new(head.source.clone(), head.start, end))
}

/// Where each part of `pattern` that holds a value to a case stands, as a `let`'s frames take it apart: each field of a tuple by an arm of its own, and a constructor, or a structure that writes one within, by one arm for all it writes, at its head.
fn held_cases(pattern: &Pattern) -> Vec<Option<Span>> {
    recurse(|| match Compound::of(pattern) {
        Some(Compound::Tuple { tuple, .. }) => tuple
            .fields
            .iter()
            .flat_map(|field| held_cases(&field.value))
            .collect(),
        Some(Compound::Held { pattern, head }) if holds_constructor(pattern) => {
            vec![head.cloned()]
        }
        Some(Compound::Held { .. }) | None => Vec::new(),
    })
}

/// Whether `pattern` holds a constructor anywhere, which holds the value it takes apart to a case.
fn holds_constructor(pattern: &Pattern) -> bool {
    recurse(|| match pattern {
        Pattern::Binder(_) | Pattern::Wildcard(_) => false,
        Pattern::Tuple(TuplePattern { fields, .. }) => {
            fields.iter().any(|field| holds_constructor(&field.value))
        }
        Pattern::Struct(StructPattern { fields, .. }) => fields
            .iter()
            .any(|(_, field)| holds_constructor(&field.value)),
        Pattern::Variant { .. } => true,
    })
}

/// The term a resolved name lowers to: a declaration as it is written, whose instance elaboration chooses, or the binder it is.
pub fn reference(resolved: curios_core::Mention) -> Lowered {
    match resolved {
        curios_core::Mention::Declaration(name) => Lowered::written(name),
        curios_core::Mention::Local(local) => Lowered::var(curios_core::Var::free(local)),
    }
}
