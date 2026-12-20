use {
    crate::*,
    std::{
        cell::Cell,
        sync::{Arc, Mutex},
    },
    tracing_core::{
        Dispatch, Event, Interest, LevelFilter, Metadata, Subscriber, dispatcher,
        span::{Attributes, Id, Record},
    },
};

/// A recorder that listens to every site and keeps nothing.
struct Everything;

impl Subscriber for Everything {
    fn register_callsite(&self, _: &'static Metadata<'static>) -> Interest {
        Interest::always()
    }

    fn enabled(&self, _: &Metadata<'_>) -> bool {
        true
    }

    fn max_level_hint(&self) -> Option<LevelFilter> {
        Some(LevelFilter::TRACE)
    }

    fn new_span(&self, _: &Attributes<'_>) -> Id {
        Id::from_u64(1)
    }

    fn record(&self, _: &Id, _: &Record<'_>) {}

    fn record_follows_from(&self, _: &Id, _: &Id) {}

    fn event(&self, _: &Event<'_>) {}

    fn enter(&self, _: &Id) {}

    fn exit(&self, _: &Id) {}
}

/// Each instrument's site once, its every value counted in `evaluated` as it is evaluated.
fn instrumented(evaluated: &Cell<u64>) {
    let counted = || {
        evaluated.set(evaluated.get() + 1);
        7_u64
    };
    profile!("instrumented", size = counted());
    sample!("instrumented::size", counted());
    let _judged = judged!("instrumented", counted(), flow_in = Some(counted()));
}

// Holds in a process no recorder was ever set in, as nextest runs each test: what the recorders answered of a site is kept until a recorder is next set, so a site a recorder heard evaluates its values after that recorder is gone, as `tracing`'s own sites do, and run in one process after the test beside it this one fails.
#[test]
fn a_site_nobody_listens_to_evaluates_no_value() {
    let evaluated = Cell::new(0);
    instrumented(&evaluated);

    assert_eq!(evaluated.get(), 0);
}

#[test]
fn a_site_a_recorder_listens_to_evaluates_each_value_once() {
    let evaluated = Cell::new(0);
    dispatcher::with_default(&Dispatch::new(Everything), || instrumented(&evaluated));

    assert_eq!(evaluated.get(), 4);
}

/// A recorder that keeps what it reads of each span's values, as it was created and as it was recorded onto.
#[derive(Clone, Default)]
struct Kept(Arc<Mutex<Vec<Written>>>);

impl Kept {
    fn keep(&self, values: &Values<'_>) {
        self.0.lock().expect("what is kept").push(values.read());
    }
}

impl Recorder for Kept {
    fn hears(&self, _: Instrument) -> bool {
        true
    }

    fn created(&self, _: u64, _: Origin, values: Values<'_>) {
        self.keep(&values);
    }

    fn recorded(&self, _: u64, values: Values<'_>) {
        self.keep(&values);
    }

    fn entered(&self, _: u64) {}

    fn exited(&self, _: u64) {}

    fn closed(&self, _: u64) {}

    fn sampled(&self, _: Origin, _: Values<'_>) {}
}

#[test]
fn a_flow_is_read_apart_from_every_value() {
    let kept = Kept::default();
    heard_by(kept.clone(), || {
        let judged = judged!("flowing", "asked", flow_in = Some(1));
        judged.held().flow_out(2);
    });

    let written = kept.0.lock().expect("what is kept");
    assert_eq!(
        written
            .iter()
            .map(|written| (written.flows_in.clone(), written.flows_out.clone()))
            .collect::<Vec<_>>(),
        [(vec![1], vec![]), (vec![], vec![2])]
    );
    assert!(
        written
            .iter()
            .flat_map(|written| &written.values)
            .all(|value| value.name != FLOW_IN && value.name != FLOW_OUT)
    );
}
