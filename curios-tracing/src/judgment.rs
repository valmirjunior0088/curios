//! A judgment: the span of one judgment a checker makes, which holds its question from where it opens and records what the checker concludes of it as methods of its own, so a field is a method that exists or does not compile.
//!
//! **One site shape for every judgment.** Every judgment's site declares the same fields, in one order ([`FIELDS`]): what a judgment carries from its beginning, its question, the flow into it, how classing asked and a solution's check, and what is recorded of it once its rule returns, its outcome, the flows out of it, the type it found, the algebra's step, a solution's check and the name a solution would carry out of its scope. A field nothing wrote is no value, so a reader reads what a judgment recorded and nothing else.

use {
    crate::Site,
    std::fmt,
    tracing::{Span, span::EnteredSpan},
    tracing_core::{
        field::{self, DisplayValue, Value},
        metadata::Kind,
    },
};

/// The field a judgment's span holds its question in, as its hearing wrote it: what a reader tells a judgment's slice from any other by.
pub const QUESTION: &str = "question";

/// The field a judgment's span holds what its rule concluded in, an [`Outcome`]'s name, recorded once the rule returns, which the recorder writes where the slice ends.
pub const OUTCOME: &str = "outcome";

/// The field a judgment's span records each flow out of it in ([`Held::flow_out`]), which a recorder is handed apart from every value.
pub const FLOW_OUT: &str = "flow_out";

/// The field a judgment's span is created holding the flow into it in ([`Opening::flow_in`]), which a recorder is handed apart from every value.
pub const FLOW_IN: &str = "flow_in";

/// The field a typing records the type it inferred in.
const TYPE: &str = "type";

/// The field the algebra's chain records the step that ended it in.
const STEP: &str = "step";

/// The field a classing holds how it asked in.
const ASKED: &str = "asked";

/// The field a solution holds the check it took in.
const CHECK: &str = "check";

/// The field a solution records the binder it would carry out of its scope in.
const NAME: &str = "name";

/// Every field a judgment's site declares, in their order: those it may carry from its beginning, then those recorded of it after.
const FIELDS: &[&str] = &[
    QUESTION, FLOW_IN, ASKED, CHECK, OUTCOME, FLOW_OUT, TYPE, STEP, NAME,
];

impl Site {
    /// The site of a judgment by the rule named `rule`, in module `target`, standing at `itself`.
    pub const fn judgment(rule: &'static str, target: &'static str, itself: &'static Site) -> Self {
        Self::of(rule, target, FIELDS, Kind::SPAN, itself)
    }

    /// A judgment of this site, opened on what `opening` carries and entered until it is dropped.
    pub fn judged(&'static self, opening: Opening<'_>) -> Judgment {
        let Opening {
            question,
            flow_in,
            asked,
            check,
        } = opening;
        let values: [Option<&dyn Value>; 9] = [
            Some(&question),
            flow_in.as_ref().map(|flow| flow as &dyn Value),
            asked.as_ref().map(|asked| asked as &dyn Value),
            check.as_ref().map(|check| check as &dyn Value),
            None,
            None,
            None,
            None,
            None,
        ];

        Judgment::opened(self.created(&values))
    }
}

/// What a judgment carries from where it opens: its question, which [`judged!`](macro@crate::judged) writes, and each field written after it, a method of its own.
pub struct Opening<'a> {
    question: DisplayValue<&'a dyn fmt::Display>,
    flow_in: Option<u64>,
    asked: Option<&'static str>,
    check: Option<&'static str>,
}

impl<'a> Opening<'a> {
    /// A judgment asking `question`, which a recorder writes by its `Display` only where it listens.
    pub fn asking(question: &'a dyn fmt::Display) -> Self {
        Self {
            question: field::display(question),
            flow_in: None,
            asked: None,
            check: None,
        }
    }

    /// The flow the judgment ends where it begins, where one leads to it: the link into its slice from the slice whose end opened that flow ([`Held::flow_out`]).
    pub fn flow_in(self, flow: Option<u64>) -> Self {
        Self {
            flow_in: flow,
            ..self
        }
    }

    /// How a classing asked whether its atoms are one.
    pub fn asked(self, asked: &'static str) -> Self {
        Self {
            asked: Some(asked),
            ..self
        }
    }

    /// The check a solution was planned by.
    pub fn check(self, check: &'static str) -> Self {
        Self {
            check: Some(check),
            ..self
        }
    }
}

/// A judgment opened, entered until it is dropped, on the thread that opened it, so the judgments its rule asks in turn are opened inside it; what is recorded of it once its rule returns is a method of its own.
#[must_use = "a judgment is exited where it is dropped, so one dropped at once holds none of the judgments its rule asks"]
pub struct Judgment {
    entered: EnteredSpan,
}

impl Judgment {
    /// `span` entered as a judgment.
    fn opened(span: Span) -> Self {
        Self {
            entered: span.entered(),
        }
    }

    /// No judgment: what a site nobody listens to opens.
    pub fn unheard() -> Self {
        Self {
            entered: Span::none().entered(),
        }
    }

    /// What the judgment's rule concluded ([`OUTCOME`]).
    #[inline]
    pub fn outcome(&self, outcome: Outcome) {
        self.entered.record(OUTCOME, outcome.name());
    }

    /// The type a typing inferred, as its hearing wrote it.
    #[inline]
    pub fn type_(&self, type_: &str) {
        self.entered.record(TYPE, type_);
    }

    /// The step of the algebra's chain that ended it.
    #[inline]
    pub fn step(&self, step: &'static str) {
        self.entered.record(STEP, step);
    }

    /// The check a solution took.
    #[inline]
    pub fn check(&self, check: &'static str) {
        self.entered.record(CHECK, check);
    }

    /// The binder a solution would carry out of its scope, as its hearing wrote it.
    #[inline]
    pub fn name(&self, name: &str) {
        self.entered.record(NAME, name);
    }

    /// The judgment as a handle a flow out of it is drawn on, a clone of its span, which a caller keeps where the judgment may be open still or entered again.
    pub fn held(&self) -> Held {
        Held(Span::clone(&self.entered))
    }
}

/// A handle to a judgment, kept to draw a flow out of it while its slice may be open still or entered again, on whichever thread holds it.
#[derive(Debug, Clone)]
pub struct Held(Span);

impl Held {
    /// A flow out of the judgment, by its id: the recorder writes it where the judgment's slice open now ends, or where none is, where its next one ends, as a flow that slice opens to the slice whose beginning ends it ([`Opening::flow_in`]). An id is drawn where the link it stands for is made, one a link, so a slice leads out to as many as it links to, and a flow nothing ends draws nothing.
    #[inline]
    pub fn flow_out(&self, flow: u64) {
        self.0.record(FLOW_OUT, flow);
    }
}

/// What a judgment's rule concluded, which the recorder writes by its [`name`](Outcome::name) where the judgment's slice ends ([`OUTCOME`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    /// The judgment's relation holds.
    Holds,
    /// The judgment's relation holds under no solution of what is unknown in it: a refusal.
    Mismatch,
    /// The judgment could not decide yet, what is unknown in it unsolved.
    Blocked,
    /// The judgment stopped short of a verdict, its budget run out or a term it met ill-formed: a refusal.
    Failed,
    /// The judgment reached no verdict of its own and handed back what is left to judge — a pair, an operation's operands, atoms to class — which its checker judges next.
    Reduced,
}

impl Outcome {
    /// The outcome's name, what a reader of a judgment reads it by.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Holds => "holds",
            Self::Mismatch => "mismatch",
            Self::Blocked => "blocked",
            Self::Failed => "failed",
            Self::Reduced => "reduced",
        }
    }
}
