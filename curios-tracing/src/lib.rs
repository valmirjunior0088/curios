//! The macros a site instruments with, each a token template over `tracing`, whose callsite asks one relaxed load whether anything listens before it builds a span or evaluates a field. Four macros ask four questions — how long, how big, why, and what a checker concluded:
//!
//! - [`profile!`](macro@crate::profile) as the first statement of a function times the whole function. It takes fields after the name — a `group` field is what makes a per-item span report *which item* rather than an average over all of them — and an `=>` form times one expression rather than the enclosing function.
//! - [`sample!`](macro@crate::sample) records a *magnitude* — how many, how wide, how deep. It is for a number that varies; a site that would always record the same number is a call counter, and a span already counts its calls.
//! - [`note!`](macro@crate::note) states *why* a decision went the way it did, for a refusal that has neither a duration nor a size.
//! - [`judged!`](macro@crate::judged) opens one judgment a checker makes, holding its question and, once its rule returns, what it concluded, the judgments it asks in turn opened inside it.
//!
//! Nothing here records: `curios-profile` is the recorder a program installs, and its README states why every build carries these sites and what each instrument answers. Why a span is a macro of this crate rather than `tracing::instrument` is `README.md`'s decision.

// The path the macros expand through, so a site that instruments names no `tracing` of its own, and the one the recorder implements the subscriber through.
pub use tracing;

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
/// Fields follow the name after a comma, in `tracing`'s own syntax. A `group` field is the one a fold reads: it aggregates each distinct value as its own row, which is how a per-item span answers *which item* rather than *how long in total*.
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
/// **A name a reader asks the recorder for is its owner's constant.** The name is any constant `&'static str`, and one that a measurement or a test reads a fold's rows by is a `pub const` beside the function that opens the span, which the reader reads by its path, so the two never part. The same holds for the name of a [`sample!`](macro@crate::sample) and for a `group` value a reader asks for.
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

/// Note why a decision went the way it did — the instrument for a refusal, which has neither a duration nor a size.
///
/// Takes `tracing`'s own event syntax, so a call site states the note and nothing else, and what it formats is formatted only while a recorder listens:
///
/// ```text
/// note!(target: "curios_elab::solve", meta = id.0, "failed: occurs check");
/// ```
///
/// **For a path taken rarely.** A note costs a row every time it fires and says nothing a fold aggregates, so it belongs where a solver gives up, falls back or contradicts itself — never on a path taken per call. The question it answers is *why this one*, and a note that fires on everything answers it about nothing.
#[macro_export]
macro_rules! note {
    ($($arguments:tt)*) => {
        $crate::tracing::debug!($($arguments)*);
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

/// The field a judgment's span holds its number in: given by its hearing, one number a judgment in the run, so another judgment can name it ([`POSED_BY`]).
pub const JUDGMENT: &str = "judgment";

/// The field a judgment's span holds the [`JUDGMENT`] of the judgment it continues in: the step that posed what it asks, which concluded [`REDUCED`], or the attempt at it that waited, which concluded [`BLOCKED`]. A judgment taken up after the one it continues has ended is read beneath it all the same, as the elaborator's queue takes up a problem after the step that posed it returned, and a parked problem is retried after the attempt that waited.
pub const POSED_BY: &str = "posed_by";

/// The field a judgment's span holds the [`JUDGMENT`] of the judgment that refused what it reports in, where it is begun inside no other judgment and asks none that refuses: a hole a declaration closes on unsolved names the judgment that refused its bound, and a refusal of the hole's is read down that one's spine.
pub const REFUSED_BY: &str = "refused_by";

/// The span of one judgment a checker makes, named by `rule`, the rule that answers, holding `number` as [`JUDGMENT`], `question` as [`QUESTION`] and room for its [`OUTCOME`], recorded on the span once the rule returns. Fields follow the question after a comma, in `tracing`'s own syntax.
///
/// ```text
/// let judged = judged!(Hearing::CONVERSION, hearing.number(), hearing.converts(…)).entered();
/// …
/// judged.record(OUTCOME, outcome);
/// ```
///
/// **A rule's name is the constant both checkers write it by**, never the name of the function deciding it: the judgments the two make are told alike, and a judgment nests in the span that times its function without repeating that span's name.
///
/// A judgment the rule recurses into is opened while this one is entered, so the slices nest as the rule asked them: the tree of questions that reached a verdict is the stream's nesting, and [`POSED_BY`] where a judgment is taken up after the one it continues.
#[macro_export]
macro_rules! judged {
    ($rule:expr, $number:expr, $question:expr $(, $($fields:tt)*)?) => {
        $crate::tracing::trace_span!(
            $rule,
            { $crate::JUDGMENT } = $number,
            { $crate::QUESTION } = %$question,
            { $crate::OUTCOME } = $crate::tracing::field::Empty
            $(, $($fields)*)?
        )
    };
}
