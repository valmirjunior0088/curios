//! What a checker is handed for the one declaration whose judgments are written: the declaration asked, the notation its questions are written in, the terms already written, and the mark it leaves once a checker judged it.
//!
//! **Handed, never installed.** A notation holds what one compilation spells by, so it is handed to the checkers of that compilation for the declaration asked, and a checker anywhere else finds no hearing and writes nothing.
//!
//! **Open only while the declaration is judged.** A checker holds its hearing for every item it judges, opens it as it starts an item declaring the declaration asked, and closes it as the item ends, so what it judges of any other item, or of no item, writes nothing. Each checker is handed a hearing of its own, so neither opens or closes the other's.
//!
//! **A judgment is written in one form, whichever checker makes it**: named by its rule, its question written by this type, and what it concludes in the words `curios-tracing` reads it by (`curios_tracing::HOLDS` and the rest), so the judgments both checkers make are told alike by their text. A rule's name is no function's, so a judgment nests in the span that times the function deciding it without repeating that span's name.
//!
//! **A link is numbered, once in the run.** Every hearing made for one ask hands out numbers from one count, so a number names one link whichever checker and thread drew it: the elaborator's queue takes a problem up after the step that posed it returned, and the flow that step's judgment leads out of by that number is the one the problem's judgment ends (`curios_tracing::FLOW_OUT`, `curios_tracing::FLOW_IN`). The elaborator numbers the judgments it holds in force from the same count.
//!
//! **A term is written once a hearing.** A declaration's judgments ask about the same terms over and over, a type at every comparison under it, so each term is written the first time it is asked about and read back after, by the term it holds.

use {
    crate::{Global, Level, Notation, Term, UniverseConstraint},
    std::{
        cell::{Cell, RefCell},
        collections::HashMap,
        fmt,
        rc::Rc,
        sync::{
            Arc,
            atomic::{AtomicBool, AtomicU64, Ordering},
        },
    },
};

/// The declaration whose judgments are written, and what writes them, handed to a checker by whoever asked for them.
pub struct Hearing {
    asked: Global,
    notation: Rc<dyn Notation>,
    /// Whether the item being judged declares the declaration asked ([`Hearing::open`]).
    open: Cell<bool>,
    /// Each term written in this hearing, by the term it holds: a term's hash is cached on it and its equality compares pointers first, so a term asked about again is found for one lookup.
    written: RefCell<HashMap<Term, Rc<str>>>,
    /// Shared with whoever asked, who reads it once the run is over: a run may judge on more than one thread, and every hearing made for one ask marks the one flag.
    heard: Arc<AtomicBool>,
    /// The count every hearing made for one ask numbers from ([`Hearing::number`]).
    numbered: Arc<AtomicU64>,
}

impl Hearing {
    /// The rule deciding whether two terms are one: what a judgment of it is named, in either checker.
    pub const CONVERSION: &str = "conversion";

    /// The rule deciding whether a term of one type may stand where another is wanted.
    pub const SUBSUMPTION: &str = "subsumption";

    /// The rule deciding what two intrinsics are to each other by the carriers' algebra, conversion's chain both checkers share, and what a `Bool` connective is to the term beside it by the diagram they share, or handing back what is left to compare.
    pub const ALGEBRA: &str = "algebra";

    /// The rule deciding which opaque atoms are one class, by asking its checker's conversion of them.
    pub const CLASSING: &str = "classing";

    /// The rule deciding whether a term has a type: checked against one, or one inferred for it.
    pub const TYPING: &str = "typing";

    /// The rule deciding whether a metavariable is solved by the candidate a comparison offers it, or, as its declaration closes on it unsolved, by any.
    pub const SOLUTION: &str = "solution";

    /// The rule deciding whether a bound follows from the facts in scope, by a proof the elaborator's procedure writes and checks.
    pub const ENTAILMENT: &str = "entailment";

    /// The rule deciding whether one level is at most another, or two levels are one, as the constraint is asked.
    pub const LEVEL: &str = "level";

    /// The rule deciding whether the level constraints a declaration closes on have a model, which closes its levels into its scheme.
    pub const LEVELS: &str = "levels";

    /// The elaborator taking up again work that waited — a check, a bound, a comparison parked until a metavariable it waited on was solved — asking what the work asks: it holds where the work completes, is blocked where the work parks again, and refuses where the work does.
    pub const RETRY: &str = "retry";

    /// A hearing of `asked`, writing its terms through `notation`, marking `heard` once a checker opens it, and numbering what it numbers from `numbered`.
    pub fn new(
        asked: Global,
        notation: Rc<dyn Notation>,
        heard: Arc<AtomicBool>,
        numbered: Arc<AtomicU64>,
    ) -> Self {
        Self {
            asked,
            notation,
            open: Cell::new(false),
            written: RefCell::default(),
            heard,
            numbered,
        }
    }

    /// Open this hearing while the item judged next declares `declared`, where one of them is the declaration asked, and close it otherwise. Where it opens, it is marked heard.
    pub fn open(&self, declared: &[Global]) {
        let open = declared.contains(&self.asked);
        if open {
            self.heard.store(true, Ordering::Relaxed);
        }
        self.open.set(open);
    }

    /// Close this hearing: what follows the item judged is no judgment of it.
    pub fn close(&self) {
        self.open.set(false);
    }

    /// Whether the item being judged declares the declaration asked: whether a judgment is written.
    pub fn is_open(&self) -> bool {
        self.open.get()
    }

    /// The number drawn next, a flow's or a judgment's the elaborator holds in force: one in the run, whichever hearing of the ask gives it.
    pub fn number(&self) -> u64 {
        self.numbered.fetch_add(1, Ordering::Relaxed)
    }

    /// The question whether `this` and `that` are one, at `type_` where the comparison is handed one.
    pub fn converts(&self, this: &Term, that: &Term, type_: Option<&Term>) -> String {
        let (this, that) = (self.term(this), self.term(that));
        match type_ {
            Some(type_) => format!("{this} ≡ {that} : {}", self.term(type_)),
            None => format!("{this} ≡ {that}"),
        }
    }

    /// The question whether a term of type `lower` may stand where `upper` is wanted.
    pub fn subsumes(&self, lower: &Term, upper: &Term) -> String {
        format!("{} ≤ {}", self.term(lower), self.term(upper))
    }

    /// The question whether every one of `terms` is one with every other, at no type.
    pub fn are_one<'t>(&self, terms: impl IntoIterator<Item = &'t Term>) -> String {
        terms
            .into_iter()
            .map(|term| self.term(term))
            .collect::<Vec<_>>()
            .join(" ≡ ")
    }

    /// The question whether a term has `type_`, the term as `written`: a Core term as [`Hearing::term`] writes it, or a lowered one as the elaborator is handed it, in the notation this hearing writes Core in.
    pub fn checks(&self, written: &str, type_: &Term) -> String {
        format!("{written} : {}", self.term(type_))
    }

    /// The question whether `metavariable` is solved by `candidate`.
    pub fn solves(&self, metavariable: &Term, candidate: &Term) -> String {
        format!("{} := {}", self.term(metavariable), self.term(candidate))
    }

    /// The question whether `lower` is at most `upper`.
    pub fn bounds(&self, lower: &Level, upper: &Level) -> String {
        format!(
            "{} ≤ {}",
            self.notation.level(lower),
            self.notation.level(upper)
        )
    }

    /// The question whether `left` and `right` are one level.
    pub fn equates(&self, left: &Level, right: &Level) -> String {
        format!(
            "{} = {}",
            self.notation.level(left),
            self.notation.level(right)
        )
    }

    /// The question whether every one of `constraints` holds at once.
    pub fn constraints<'c>(
        &self,
        constraints: impl IntoIterator<Item = &'c UniverseConstraint>,
    ) -> String {
        constraints
            .into_iter()
            .map(|constraint| self.bounds(&constraint.lower, &constraint.upper))
            .collect::<Vec<_>>()
            .join(", ")
    }

    /// `term`, written once in this hearing: the question what type it has, and an answer that is a term.
    pub fn term(&self, term: &Term) -> Rc<str> {
        if let Some(written) = self.written.borrow().get(term) {
            return Rc::clone(written);
        }
        let written: Rc<str> = self.notation.term(term).into();
        self.written
            .borrow_mut()
            .insert(term.clone(), Rc::clone(&written));
        written
    }
}

impl fmt::Debug for Hearing {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("Hearing")
            .field("asked", &self.asked)
            .field("open", &self.open.get())
            .finish_non_exhaustive()
    }
}
