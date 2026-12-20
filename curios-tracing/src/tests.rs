use {
    crate::*,
    std::cell::Cell,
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
