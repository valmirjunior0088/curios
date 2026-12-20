//! A site: the static an instrument's macro writes where it is used, a callsite of `tracing-core`'s made of the constructors it publishes, and what a site is handed to write.
//!
//! **A site costs what a `tracing` site costs where nothing listens.** [`Site::listened`] reads the maximum level a recorder asked for inline, one relaxed load, and asks the site's interest out of line past it, as `tracing`'s macros guard their own callsites; a field's value is evaluated only once a site is listened to, so a site nobody records evaluates none. What a site binds holds `tracing`'s own entered span, exited inline where it is dropped, on the thread that entered it and no other, and recorded onto inline across crates too, so the empty span a site nobody listens to binds calls nothing.
//!
//! **A site's values are made by the one constructor `tracing-core` hides.** A span's or an event's values are a `ValueSet`, which `FieldSet::value_set` and `FieldSet::value_set_all` alone make, both hidden from its documentation as its macros' own; every expansion of a `tracing` 0.1 macro calls one in the crate that instruments, so neither can go within 0.1. A site takes `value_set_all`, one value or none for each of its fields in their order.

use {
    crate::{FLOW_IN, FLOW_OUT, QUESTION},
    std::fmt,
    tracing::{Span, level_filters::STATIC_MAX_LEVEL, span::EnteredSpan},
    tracing_core::{
        Event, LevelFilter,
        callsite::DefaultCallsite,
        dispatcher,
        field::{self, DisplayValue, FieldSet, Value},
        identify_callsite,
        metadata::{Kind, Level, Metadata},
    },
};

/// The field a sample's event holds its magnitude in, the one reading a recorder holds a magnitude by.
pub const VALUE: &str = "value";

/// The fields a recorder tells a judgment and its flows by ([`Instrument`](crate::Instrument)), which no site but a judgment's declares.
const JUDGMENTS_OWN: &[&str] = &[QUESTION, FLOW_IN, FLOW_OUT];

/// One instrumented place: a callsite, and the metadata a recorder is told of it — its name, the module it is in, and its fields. A macro of this crate writes it as a `static` that names itself, so its callsite and its metadata point at each other where they stand.
pub struct Site {
    callsite: DefaultCallsite,
    metadata: Metadata<'static>,
}

impl Site {
    /// The site of a span named `name` in module `target`, holding `fields`, standing at `itself`; refused where the site's static is built, a compile error, where a field is named as one of a judgment's own.
    pub const fn span(
        name: &'static str,
        target: &'static str,
        fields: &'static [&'static str],
        itself: &'static Site,
    ) -> Self {
        let mut field = 0;
        while field < fields.len() {
            let mut own = 0;
            while own < JUDGMENTS_OWN.len() {
                assert!(
                    !same(fields[field], JUDGMENTS_OWN[own]),
                    "a span's field is named `question`, `flow_in` or `flow_out`, a judgment's own, which a recorder tells a judgment and its flows by",
                );
                own += 1;
            }
            field += 1;
        }

        Self::of(name, target, fields, Kind::SPAN, itself)
    }

    /// The site of a sample named `name` in module `target`, an event holding its magnitude as [`VALUE`], standing at `itself`.
    pub const fn sample(name: &'static str, target: &'static str, itself: &'static Site) -> Self {
        Self::of(name, target, &[VALUE], Kind::EVENT, itself)
    }

    /// A site of `kind` named `name` in module `target`, holding `fields`, standing at `itself`: every site is at the level a recorder asks for to hear everything.
    pub(crate) const fn of(
        name: &'static str,
        target: &'static str,
        fields: &'static [&'static str],
        kind: Kind,
        itself: &'static Site,
    ) -> Self {
        Self {
            callsite: DefaultCallsite::new(&itself.metadata),
            metadata: Metadata::new(
                name,
                target,
                Level::TRACE,
                None,
                None,
                Some(target),
                FieldSet::new(fields, identify_callsite!(&itself.callsite)),
                kind,
            ),
        }
    }

    /// Whether a recorder listens to this site: the maximum level any recorder asked for read inline, one relaxed load, and only past it the site's interest. A site nobody listens to builds nothing and evaluates no field.
    #[inline(always)]
    pub fn listened(&'static self) -> bool {
        Level::TRACE <= STATIC_MAX_LEVEL
            && Level::TRACE <= LevelFilter::current()
            && self.interested()
    }

    /// Whether the recorder the calling thread hears takes this site: asked of every recorder standing as the site is first reached and again whenever a recorder is set, and then of the one in hand only where they answered apart. What they answered is kept until a recorder is next set, so a site a recorder heard is taken after that recorder is gone, its values made for nobody, as `tracing`'s own sites are. Out of line, so the level read is all a site nobody listens to inlines.
    #[inline(never)]
    fn interested(&'static self) -> bool {
        let interest = self.callsite.interest();

        !interest.is_never()
            && (interest.is_always()
                || dispatcher::get_default(|recorder| recorder.enabled(&self.metadata)))
    }

    /// A span of this site holding `values`, one for each of its fields in their order, entered until what is handed back is dropped.
    pub fn timed<const N: usize>(&'static self, values: [Given<'_>; N]) -> Timed {
        let held = values.each_ref().map(|given| Some(given.value()));

        Timed {
            _entered: self.created(&held).entered(),
        }
    }

    /// One observation of this sample's magnitude.
    pub fn sampled(&'static self, magnitude: u64) {
        Event::dispatch(
            &self.metadata,
            &self
                .metadata
                .fields()
                .value_set_all(&[Some(&magnitude as &dyn Value)]),
        );
    }

    /// A span of this site holding `values`, one or none for each of its fields in their order.
    pub(crate) fn created(&'static self, values: &[Option<&dyn Value>]) -> Span {
        Span::new(
            &self.metadata,
            &self.metadata.fields().value_set_all(values),
        )
    }
}

/// What [`profile!`](macro@crate::profile) binds: the span it opened, entered until the end of the scope it was opened in, on the thread that opened it, and no span where nothing listens.
#[must_use = "a span is exited where what entered it is dropped"]
pub struct Timed {
    _entered: EnteredSpan,
}

impl Timed {
    /// No span: what a site nobody listens to binds.
    pub fn unheard() -> Self {
        Self {
            _entered: Span::none().entered(),
        }
    }
}

/// Whether `left` and `right` are the same text, compared as a constant can.
const fn same(left: &str, right: &str) -> bool {
    let (left, right) = (left.as_bytes(), right.as_bytes());
    if left.len() != right.len() {
        return false;
    }
    let mut at = 0;
    while at < left.len() {
        if left[at] != right[at] {
            return false;
        }
        at += 1;
    }

    true
}

/// A value a site writes into one of its fields: a number or a bool by value, a text, or anything shown by its `Display`, by reference and unformatted, which a recorder formats only where it listens, inside its own work.
pub struct Given<'a>(Writing<'a>);

/// A value as `tracing-core` is handed it.
enum Writing<'a> {
    Unsigned(u64),
    Bool(bool),
    Text(&'a str),
    Shown(DisplayValue<&'a dyn fmt::Display>),
}

impl Given<'_> {
    /// The value as `tracing-core` reads it.
    fn value(&self) -> &dyn Value {
        match &self.0 {
            Writing::Unsigned(number) => number,
            Writing::Bool(truth) => truth,
            Writing::Text(text) => text,
            Writing::Shown(shown) => shown,
        }
    }
}

impl From<u64> for Given<'_> {
    fn from(number: u64) -> Self {
        Self(Writing::Unsigned(number))
    }
}

impl From<usize> for Given<'_> {
    fn from(number: usize) -> Self {
        Self(Writing::Unsigned(number.magnitude()))
    }
}

impl From<bool> for Given<'_> {
    fn from(truth: bool) -> Self {
        Self(Writing::Bool(truth))
    }
}

impl<'a> From<&'a str> for Given<'a> {
    fn from(text: &'a str) -> Self {
        Self(Writing::Text(text))
    }
}

impl<'a, T: fmt::Display> From<&'a T> for Given<'a> {
    fn from(shown: &'a T) -> Self {
        Self(Writing::Shown(field::display(shown)))
    }
}

/// A count a [`sample!`](macro@crate::sample) records: a number no less than nought, which every type implementing it holds whole in a `u64`.
pub trait Magnitude {
    fn magnitude(self) -> u64;
}

impl Magnitude for u64 {
    fn magnitude(self) -> u64 {
        self
    }
}

impl Magnitude for u32 {
    fn magnitude(self) -> u64 {
        u64::from(self)
    }
}

impl Magnitude for usize {
    // No target Rust builds for has a `usize` wider than 64 bits.
    fn magnitude(self) -> u64 {
        self as u64
    }
}
