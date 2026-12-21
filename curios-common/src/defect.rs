//! What the compiler says of a defect of its own, wherever it says it: a panic's report, and a refusal of the compiler's own making that stops before it does harm.
//!
//! **A panic is told once, in one report** ([`CompilerFault::report`]), which the command line's hook writes, the language server shows at the document whose check it stopped, and the browser build throws to the page. What the panic said and where it stopped are all a hook is handed and all a catch can learn: a catch is handed the payload alone, so the hook keeps where the panic stopped for a catch on its thread ([`CompilerFault::hooked`], [`CompilerFault::caught`]).

#[cfg(test)]
mod tests;

use {
    crate::Report,
    std::{any::Any, cell::RefCell, panic::PanicHookInfo},
};

/// The line that closes what the compiler says of a defect of its own: whose it is, and where it is reported, the workspace's repository as its manifest states it.
pub const DEFECT_LINE: &str = concat!(
    "a bug of the compiler's: report it at ",
    env!("CARGO_PKG_REPOSITORY"),
    "/issues"
);

thread_local! {
    /// Where the last panic on this thread stopped, as its hook kept it for a catch on the thread to take.
    static STOPPED_AT: RefCell<Option<String>> = const { RefCell::new(None) };
}

/// A panic of the compiler's, as its report tells it: what it said, where it said something as text, and where it stopped, where that is known.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompilerFault {
    pub said: Option<String>,
    pub at: Option<String>,
}

impl CompilerFault {
    /// The panic a hook is handed, with where it stopped kept for a catch on this thread ([`CompilerFault::caught`]).
    pub fn hooked(panicked: &PanicHookInfo<'_>) -> Self {
        let at = panicked.location().map(ToString::to_string);
        STOPPED_AT.with(|kept| kept.borrow_mut().clone_from(&at));

        Self {
            said: panicked.payload_as_str().map(str::to_owned),
            at,
        }
    }

    /// The panic a catch on this thread is handed as `payload`, where it stopped as the hook kept it: nowhere known where no hook of these saw it.
    pub fn caught(payload: &(dyn Any + Send)) -> Self {
        // A `panic!` and an `expect` hand over their message as a `&str` or a `String`; another payload says nothing as text.
        let said = payload
            .downcast_ref::<&str>()
            .map(|said| (*said).to_owned())
            .or_else(|| payload.downcast_ref::<String>().cloned());

        Self {
            said,
            at: STOPPED_AT.with(|kept| kept.borrow_mut().take()),
        }
    }

    /// The report a panic is told in, under `compiler fault`, which tags nothing else: what it said, where it stopped, and whose it is.
    pub fn report(&self) -> Report {
        let report = Report::unlocated("compiler fault").stating(match &self.said {
            Some(said) => format!("the compiler stopped on a defect of its own: {said}"),
            None => "the compiler stopped on a defect of its own, and its panic carried no message"
                .to_owned(),
        });
        let report = match &self.at {
            Some(at) => report.stating(format!("it stopped at {at}")),
            None => report,
        };

        report.stating(DEFECT_LINE)
    }
}
