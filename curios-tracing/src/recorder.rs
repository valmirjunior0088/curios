//! A recorder: what hears the sites of this crate, a trait of its own, and the scopings that set one — for the calling thread, for the process, or handed to a thread a spawner starts.
//!
//! **What every recorder shares is this crate's.** A span's id, the handles a span is shared by and when its last one goes, and which sites a recorder was asked about are kept here, beneath `tracing-core`'s dispatch, which a recorder never names: a recorder hears a site's spans created, recorded onto, entered, exited and closed, and its samples, each with what the site wrote.
//!
//! **A recorder's own work is its own.** Every callback runs inside [`Recorder::own`], what this crate keeps for the recorder there included, so a recorder that reads what its thread allocates counts all of it apart from the work it records.

use {
    crate::{FLOW_IN, FLOW_OUT, QUESTION},
    std::{
        collections::HashMap,
        error, fmt,
        sync::{
            Mutex,
            atomic::{AtomicU64, Ordering},
        },
    },
    tracing_core::{
        Dispatch, Event, Interest, LevelFilter, Metadata, Subscriber, dispatcher,
        field::{Field, Visit},
        span::{Attributes, Id, Record},
    },
};

/// What hears the sites of this crate: asked whether it hears the instrument that wrote a site ([`Recorder::hears`]), it is told each span of the sites it hears created, recorded onto, entered, exited and closed, and each sample, on the thread the site ran on.
pub trait Recorder: Send + Sync + 'static {
    /// Whether this recorder hears the sites `instrument` writes: asked as a site is first reached, again whenever a recorder is set, and at every reach where the recorders standing answer apart.
    fn hears(&self, instrument: Instrument) -> bool;

    /// A span of `origin`'s site, numbered `id` until it closes, created holding `values`.
    fn created(&self, id: u64, origin: Origin, values: Values<'_>);

    /// `values`, recorded onto the span numbered `id` after its creation.
    fn recorded(&self, id: u64, values: Values<'_>);

    /// The span numbered `id`, entered on the calling thread.
    fn entered(&self, id: u64);

    /// The span numbered `id`, exited on the calling thread: the one it entered last.
    fn exited(&self, id: u64);

    /// The span numbered `id`, closed: no handle to it is left, and its number may be another's after it.
    fn closed(&self, id: u64);

    /// One observation of `origin`'s sample, its magnitude among `values`.
    fn sampled(&self, origin: Origin, values: Values<'_>);

    /// Run `callback`, the recorder's own work on the calling thread — each of its callbacks, with what this crate keeps for it there — which a recorder that reads what its thread allocates counts apart from the work it records. A recorder that reads nothing of its thread runs it as it is.
    fn own<T>(&self, callback: impl FnOnce() -> T) -> T {
        callback()
    }
}

/// What a recorder is told of a site: its name, the module it stands in, and the instrument that wrote it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Origin {
    pub name: &'static str,
    pub target: &'static str,
    pub instrument: Instrument,
}

impl Origin {
    /// The site `site` describes.
    fn of(site: &Metadata<'static>) -> Self {
        Self {
            name: site.name(),
            target: site.target(),
            instrument: Instrument::of(site),
        }
    }
}

/// The macro a site was written by.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Instrument {
    /// [`profile!`](macro@crate::profile): a span that times.
    Profile,
    /// [`sample!`](macro@crate::sample): an observation of a magnitude.
    Sample,
    /// [`judged!`](macro@crate::judged): a judgment a checker makes.
    Judgment,
}

impl Instrument {
    /// The instrument that wrote `site`: an event is a sample's, and a span holding a question a judgment's, a field no other span may be declared with ([`Site::span`](crate::Site::span)).
    fn of(site: &Metadata<'_>) -> Self {
        if site.is_event() {
            Self::Sample
        } else if site.fields().field(QUESTION).is_some() {
            Self::Judgment
        } else {
            Self::Profile
        }
    }
}

/// What a site wrote, read inside the recorder's own callback ([`Values::read`]), so whatever reading it allocates is the recorder's own work.
pub struct Values<'a>(Handed<'a>);

/// What `tracing-core` hands a recorder a site's values in.
enum Handed<'a> {
    Created(&'a Attributes<'a>),
    Recorded(&'a Record<'a>),
    Sampled(&'a Event<'a>),
}

impl Values<'_> {
    /// Every value the site wrote, by its field's name, in the order its fields stand, but a flow: a flow into the span, or out of it, is the number it was written as, apart.
    pub fn read(&self) -> Written {
        let mut written = Written::default();
        match self.0 {
            Handed::Created(attributes) => attributes.record(&mut written),
            Handed::Recorded(record) => record.record(&mut written),
            Handed::Sampled(event) => event.record(&mut written),
        }

        written
    }
}

/// What a site wrote: its values, and the flows into and out of its span by their ids.
#[derive(Debug, Default)]
pub struct Written {
    pub values: Vec<Value>,
    /// The flows the span ends where its slice begins ([`Opening::flow_in`](crate::Opening::flow_in)).
    pub flows_in: Vec<u64>,
    /// The flows the span's slice opens where it ends ([`Held::flow_out`](crate::Held::flow_out)).
    pub flows_out: Vec<u64>,
}

impl Written {
    fn put(&mut self, field: &Field, reading: Reading) {
        self.values.push(Value {
            name: field.name(),
            reading,
        });
    }
}

/// Every value a site wrote, whatever its type: one that a reading kept only where it knew its field would drop one a site added, so a value is read or it is not written.
impl Visit for Written {
    fn record_debug(&mut self, field: &Field, value: &dyn fmt::Debug) {
        self.put(field, Reading::Text(format!("{value:?}")));
    }

    fn record_str(&mut self, field: &Field, value: &str) {
        self.put(field, Reading::Text(value.to_string()));
    }

    // A flow is told by its field's name, which no site but a judgment's declares (`Site::span`), so what this routes as a flow is a judgment's.
    fn record_u64(&mut self, field: &Field, value: u64) {
        match field.name() {
            FLOW_IN => self.flows_in.push(value),
            FLOW_OUT => self.flows_out.push(value),
            _ => self.put(field, Reading::Unsigned(value)),
        }
    }

    fn record_bool(&mut self, field: &Field, value: bool) {
        self.put(field, Reading::Bool(value));
    }
}

/// One value a site wrote: its field's name, and what was written.
#[derive(Debug, Clone)]
pub struct Value {
    pub name: &'static str,
    pub reading: Reading,
}

/// A value as it was written: a number or a bool as itself, and a text, or anything shown, as its text. A site writes no signed number ([`Given`](crate::Given)), so no reading is one.
#[derive(Debug, Clone)]
pub enum Reading {
    Bool(bool),
    Unsigned(u64),
    Text(String),
}

/// Run `work` with `recorder` heard on the calling thread, and on each thread `work` hands it to ([`heard`](crate::heard)).
pub fn heard_by<T>(recorder: impl Recorder, work: impl FnOnce() -> T) -> T {
    dispatcher::with_default(&Dispatch::new(Dispatched::new(recorder)), work)
}

/// Install `recorder` for the rest of the process: heard on every thread that is not running under one [`heard_by`] set, refused where one is installed already.
pub fn install(recorder: impl Recorder) -> Result<(), Installed> {
    dispatcher::set_global_default(Dispatch::new(Dispatched::new(recorder))).map_err(|_| Installed)
}

/// What [`install`] answers where a recorder is installed already: the process keeps the first.
#[derive(Debug)]
pub struct Installed;

impl fmt::Display for Installed {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a recorder is installed for the process already")
    }
}

impl error::Error for Installed {}

/// A recorder as `tracing-core` dispatches to it: the recorder, the number the next span takes, and the spans someone cloned a handle to, by how many handles each has.
struct Dispatched<R> {
    recorder: R,
    next: AtomicU64,
    /// Empty for every span nobody clones a handle to, which is why the common path never touches it: a span closes on its first `try_close` unless it is here.
    shared: Mutex<HashMap<u64, usize>>,
}

impl<R: Recorder> Dispatched<R> {
    fn new(recorder: R) -> Self {
        Self {
            recorder,
            next: AtomicU64::new(1),
            shared: Mutex::new(HashMap::new()),
        }
    }
}

impl<R: Recorder> Subscriber for Dispatched<R> {
    // A site's metadata decides whether a recorder hears it, so its interest is always or never: `tracing-core` asks it as the site is first reached and again whenever a recorder is set, and where the recorders standing answer apart it asks `enabled` of the one in hand at every reach.
    fn register_callsite(&self, site: &'static Metadata<'static>) -> Interest {
        match self.recorder.hears(Instrument::of(site)) {
            true => Interest::always(),
            false => Interest::never(),
        }
    }

    fn enabled(&self, site: &Metadata<'_>) -> bool {
        self.recorder.hears(Instrument::of(site))
    }

    fn max_level_hint(&self) -> Option<LevelFilter> {
        Some(LevelFilter::TRACE)
    }

    fn new_span(&self, attributes: &Attributes<'_>) -> Id {
        self.recorder.own(|| {
            let id = self.next.fetch_add(1, Ordering::Relaxed);
            self.recorder.created(
                id,
                Origin::of(attributes.metadata()),
                Values(Handed::Created(attributes)),
            );

            Id::from_u64(id)
        })
    }

    fn record(&self, span: &Id, values: &Record<'_>) {
        self.recorder.own(|| {
            self.recorder
                .recorded(span.into_u64(), Values(Handed::Recorded(values)));
        });
    }

    // A causal edge between spans a site never writes: a flow is a judgment's field.
    fn record_follows_from(&self, _: &Id, _: &Id) {}

    fn event(&self, event: &Event<'_>) {
        self.recorder.own(|| {
            self.recorder
                .sampled(Origin::of(event.metadata()), Values(Handed::Sampled(event)));
        });
    }

    fn enter(&self, span: &Id) {
        self.recorder.own(|| self.recorder.entered(span.into_u64()));
    }

    fn exit(&self, span: &Id) {
        self.recorder.own(|| self.recorder.exited(span.into_u64()));
    }

    fn clone_span(&self, span: &Id) -> Id {
        self.recorder.own(|| {
            *self
                .shared
                .lock()
                .expect("a recorder's handles")
                .entry(span.into_u64())
                .or_insert(1) += 1;

            span.clone()
        })
    }

    fn try_close(&self, span: Id) -> bool {
        self.recorder.own(|| {
            let mut shared = self.shared.lock().expect("a recorder's handles");
            if let Some(holders) = shared.get_mut(&span.into_u64()) {
                *holders -= 1;
                if *holders > 0 {
                    return false;
                }
                shared.remove(&span.into_u64());
            }
            drop(shared);
            self.recorder.closed(span.into_u64());

            true
        })
    }
}
