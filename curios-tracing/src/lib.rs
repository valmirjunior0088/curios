//! The macros a site instruments with, each a token template over `tracing`, whose callsite asks one relaxed load whether anything listens before it builds a span or evaluates a field. Three macros ask three questions — how long, how big, and what a checker concluded and why:
//!
//! - [`profile!`](macro@crate::profile) as the first statement of a function times the whole function. It takes fields after the name — a `group` field is what makes a per-item span report *which item* rather than an average over all of them — and an `=>` form times one expression rather than the enclosing function.
//! - [`sample!`](macro@crate::sample) records a *magnitude* — how many, how wide, how deep. It is for a number that varies; a site that would always record the same number is a call counter, and a span already counts its calls.
//! - [`judged!`](macro@crate::judged) opens one judgment a checker makes, holding its question and, once its rule returns, what it concluded, the judgments it asks in turn opened inside it.
//!
//! Nothing here records: `curios-profile` is the recorder a program installs, whose README states why every build carries these sites and what each instrument answers, and [`heard`] carries the recorder a thread hears to the threads it spawns. Why a span is a macro of this crate rather than `tracing::instrument` is `README.md`'s decision.

// The path the macros expand through, so a site that instruments names no `tracing` of its own, and the one the recorder implements the subscriber through.
pub use tracing;

use tracing::{Dispatch, dispatcher};

/// `work`, made to run under the recorder the calling thread hears wherever it is run: what a thread the caller spawns is handed, so it hears what its spawner heard.
///
/// A recorder set for one thread alone, as a measurement's phase and a test set theirs, hears nothing a thread spawned under it does unless that thread is handed it; one installed for the whole process is every thread's already, and handing it on changes nothing.
pub fn heard<T>(work: impl FnOnce() -> T) -> impl FnOnce() -> T {
    let recorder = dispatcher::get_default(Dispatch::clone);

    move || dispatcher::with_default(&recorder, work)
}

/// Time a span: as a function's first statement it times the whole function, and with `=>` it times one expression and gives back its value.
///
/// A span is named after what it times, so a report reads as a call profile: a function's own span after the function it opens in, its family's module before it where it has one, `nat::multiply` in `multiply`, whether it opens the body or follows a return taken before the costly part; a span over one step of a function, the `=>` form or a statement opening a block or an arm, after its step; and a span that a reader asks for after the stage or the subject it times, by its owner's constant, which several functions may open so that a reader reads them as one.
///
/// ```text
/// pub fn check_definition(…) -> Result<(), Error> {
///     profile!("check_definition");
///     …
/// }
/// ```
///
/// The `=>` form is for the per-step breakdown of a loop, where timing the stepped function would aggregate every call into one row, each step named after the function it runs:
///
/// ```text
/// let changed = profile!("inline_known_calls" => inline_known_calls(module))
///     | profile!("contify_calls" => contify_calls(module));
/// ```
///
/// Fields follow the name after a comma, in `tracing`'s own syntax. A `group` field is the one an aggregate reads: the bench's sums each distinct value as its own row, and a query of the trace groups by it among a slice's arguments, which is how a per-item span answers *which item* rather than *how long in total*.
///
/// ```text
/// profile!("declaration", group = %item.keyed());
/// ```
///
/// **One row per distinct group value**, so a group is for a bounded set — top-level declarations, stages, passes — and never for a span that runs per node. The value is also formatted at *every* span creation rather than once per distinct value, so a group on a span that runs per node would pay a formatting per node.
///
/// Any other field is written with the call it describes, an argument of its slice, which is how a span answers *which call* was slow and *what it was handed*: a query of the trace, in Perfetto's UI or by `trace_processor`, orders a span's slices by duration beside their arguments. That is an investigation's question, and a field formatted at every call is an investigation's price, so such a span is added to isolate one question and removed once it is answered.
///
/// ```text
/// profile!("entails", assumed = assumed.len(), lower = ?lower, upper = ?upper);
/// ```
///
/// **A name a reader asks the recorder for is its owner's constant.** The name is any constant `&'static str`, and one that a measurement or a test reads a recording by is a `pub const` beside the function that opens the span, which the reader reads by its path, so the two never part. The same holds for the name of a [`sample!`](macro@crate::sample) and for a `group` value a reader asks for.
///
/// ```text
/// pub const ERASE_UNIT: &str = "erase_unit";
///
/// profile!(ERASE_UNIT);
/// ```
#[macro_export]
macro_rules! profile {
    ($name:expr => $expr:expr) => {{
        let __profile_guard = $crate::tracing::trace_span!($name).entered();
        $expr
    }};
    ($name:expr) => {
        let __profile_guard = $crate::tracing::trace_span!($name).entered();
    };
    ($name:expr, $($fields:tt)*) => {
        let __profile_guard = $crate::tracing::trace_span!($name, $($fields)*).entered();
    };
}

/// Record one observation of a magnitude under `name` — the sibling of [`profile!`](macro@crate::profile) for *how big* rather than *how long*.
///
/// The expression is evaluated only while a recorder listens, so a measurement that is itself expensive to compute costs a run nobody records nothing. What it writes is the one reading a recorder holds a magnitude by: an event of this name carrying a `value` field.
///
/// ```text
/// sample!("universe::substitute_positions", positions.len());
/// ```
///
/// The name is any const `&'static str`, so a wrapper macro may derive one — `concat!($name, "::nodes")` — and still land on one row per distinct name.
///
/// **A magnitude, never a tally.** A site whose value is always the same number is a call counter wearing this instrument's clothes: it costs one row per call to say what the enclosing span's own row already says, and says nothing about the inputs. Reach for a span on the operation instead, which counts its calls and times them.
#[macro_export]
macro_rules! sample {
    ($name:expr, $value:expr) => {
        $crate::tracing::event!(
            name: $name,
            target: module_path!(),
            $crate::tracing::Level::TRACE,
            value = ($value) as u64,
        );
    };
}

/// The field a judgment's span holds its question in, as its hearing wrote it: what a reader tells a judgment's slice from any other by.
pub const QUESTION: &str = "question";

/// The field a judgment's span holds what its rule concluded in, recorded once the rule returns, which the recorder writes where the slice ends.
pub const OUTCOME: &str = "outcome";

/// The [`OUTCOME`] of a judgment whose relation holds.
pub const HOLDS: &str = "holds";

/// The [`OUTCOME`] of a judgment whose relation holds under no solution of what is unknown in it: a refusal.
pub const MISMATCH: &str = "mismatch";

/// The [`OUTCOME`] of a judgment that could not decide yet, what is unknown in it unsolved.
pub const BLOCKED: &str = "blocked";

/// The [`OUTCOME`] of a judgment that stopped short of a verdict, its budget run out or a term it met ill-formed: a refusal.
pub const FAILED: &str = "failed";

/// The [`OUTCOME`] of a judgment that reached no verdict of its own and handed back what is left to judge — a pair, an operation's operands, atoms to class — which its checker judges next.
pub const REDUCED: &str = "reduced";

/// The field a span records the id of each flow its slice leads out of, once a flow, while the slice is open: the recorder writes them where the slice ends, as flows that slice opens, each to the slice whose beginning ends it ([`FLOW_IN`]). An id is drawn where the link it stands for is made, one a link, so a slice leads out to as many as it links to, and a flow nothing ends draws nothing.
pub const FLOW_OUT: &str = "flow_out";

/// The field a span is created with holding the id of the flow its slice ends where it begins: the link into it from the slice whose end opened that flow ([`FLOW_OUT`]).
pub const FLOW_IN: &str = "flow_in";

/// The span of one judgment a checker makes, named by `rule`, the rule that answers, holding `question` as [`QUESTION`], room for its [`OUTCOME`], recorded on the span once the rule returns, and for the flows it leads out of ([`FLOW_OUT`]). Fields follow the question after a comma, in `tracing`'s own syntax.
///
/// ```text
/// let judged = judged!(Hearing::CONVERSION, hearing.converts(…)).entered();
/// …
/// judged.record(OUTCOME, outcome);
/// ```
///
/// **A rule's name is the constant both checkers write it by**, never the name of the function deciding it: the judgments the two make are told alike, and a judgment nests in the span that times its function without repeating that span's name.
///
/// A judgment the rule recurses into is opened while this one is entered, so the slices nest as the rule asked them: the tree of questions that reached a verdict is the stream's nesting, and a flow where a judgment is taken up after the one it is linked to has ended ([`FLOW_OUT`], [`FLOW_IN`]).
///
/// **A flow's kind is its source's outcome.** Out of a judgment that handed its verdict on, [`REDUCED`] or [`BLOCKED`], a flow leads to the judgment that continues it — what its step posed, or the retry of work that waited in it — which is read beneath it. Out of one that refused, it leads to the judgment that reports that refusal — a hole a declaration closes on unsolved, of the bound that judgment refused — which reads the refusal beneath itself.
#[macro_export]
macro_rules! judged {
    ($rule:expr, $question:expr $(, $($fields:tt)*)?) => {
        $crate::tracing::trace_span!(
            $rule,
            { $crate::QUESTION } = %$question,
            { $crate::OUTCOME } = $crate::tracing::field::Empty,
            { $crate::FLOW_OUT } = $crate::tracing::field::Empty
            $(, $($fields)*)?
        )
    };
}
