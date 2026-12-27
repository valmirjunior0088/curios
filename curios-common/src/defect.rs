//! What the compiler says of a defect of its own, wherever it says it: a panic's report, and a refusal of the compiler's own making that stops before it does harm.
//!
//! **A panic is told once, in one report** ([`CompilerFault::report`]), which the command line's hook writes, the language server shows at the document whose check it stopped, and the browser build throws to the page. What the panic said and where it stopped are all a hook is handed, and what was being compiled is what the thread was told of its work ([`CompilerFault::during`]); a catch is handed the payload alone, so the hook keeps the fault for a catch on its thread ([`CompilerFault::hooked`], [`CompilerFault::caught`]).
//!
//! **A thread that works for another hands its panic over** ([`CompilerFault::kept`]): nobody is told of it there, and whoever waits for the work raises the fault again, whole, where it is told as its own would be ([`CompilerFault::raise`]).

#[cfg(test)]
mod tests;

use {
    crate::Report,
    std::{
        any::Any,
        backtrace::{Backtrace, BacktraceStatus},
        cell::{Cell, RefCell},
        panic::{AssertUnwindSafe, PanicHookInfo, catch_unwind, panic_any, resume_unwind},
    },
};

/// The line that closes what the compiler says of a defect of its own: whose it is, and where it is reported, the workspace's repository as its manifest states it.
pub const DEFECT_LINE: &str = concat!(
    "a bug of the compiler's: report it at ",
    env!("CARGO_PKG_REPOSITORY"),
    "/issues"
);

thread_local! {
    /// The last panic on this thread, as its hook kept it for a catch on the thread to take.
    static STOPPED: RefCell<Option<CompilerFault>> = const { RefCell::new(None) };
    /// What this thread is compiling, as a panic's report names it ([`CompilerFault::during`]).
    static COMPILING: RefCell<Option<String>> = const { RefCell::new(None) };
    /// Whether this thread's panics are handed over, so its hook tells nobody.
    static KEEPS: Cell<bool> = const { Cell::new(false) };
}

/// What a thread was compiling before the work [`CompilerFault::during`] names, put back as that work ends, by a panic too: a catch's thread goes on.
struct Outer(Option<String>);

impl Drop for Outer {
    fn drop(&mut self) {
        COMPILING.set(self.0.take());
    }
}

/// A panic of the compiler's, as its report tells it: what it said, where it said something as text, where it stopped and what it was compiling, each where that is known, with the frames it stopped in where `RUST_BACKTRACE` asks for them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompilerFault {
    pub said: Option<String>,
    pub at: Option<String>,
    pub compiling: Option<String>,
    pub frames: Option<String>,
}

impl CompilerFault {
    /// The panic a hook is handed, for it to tell: `None` where the thread's panics are handed over ([`CompilerFault::kept`]). Kept, told or not, for a catch on this thread ([`CompilerFault::caught`]).
    pub fn hooked(panicked: &PanicHookInfo<'_>) -> Option<Self> {
        let fault = panicked
            .payload()
            .downcast_ref::<Self>()
            .cloned()
            .unwrap_or_else(|| {
                let frames = Backtrace::capture();

                Self {
                    said: panicked.payload_as_str().map(str::to_owned),
                    at: panicked.location().map(ToString::to_string),
                    compiling: COMPILING.with_borrow(Clone::clone),
                    frames: (frames.status() == BacktraceStatus::Captured)
                        .then(|| frames.to_string()),
                }
            });
        STOPPED.with(|kept| kept.replace(Some(fault.clone())));

        (!Self::is_kept()).then_some(fault)
    }

    /// What `work` answers, a panic in it told as met while compiling `what`: a declaration, or the program at the stage whose work takes it whole. Whoever meets a fault can name the declaration in a report, or write their way around it. Of works one within another, the innermost is named.
    pub fn during<T>(what: impl Into<String>, work: impl FnOnce() -> T) -> T {
        let _outer = Outer(COMPILING.replace(Some(what.into())));

        work()
    }

    /// Whether a panic on this thread is handed over, and so told by no hook.
    pub fn is_kept() -> bool {
        KEEPS.get()
    }

    /// The panic a catch on this thread is handed as `payload`, where it stopped as the hook kept it: nowhere known where no hook of these saw it.
    pub fn caught(payload: &(dyn Any + Send)) -> Self {
        let kept = STOPPED.with(RefCell::take);
        if let Some(raised) = payload.downcast_ref::<Self>() {
            return raised.clone();
        }
        // A `panic!` and an `expect` hand over their message as a `&str` or a `String`; another payload says nothing as text.
        let said = payload
            .downcast_ref::<&str>()
            .map(|said| (*said).to_owned())
            .or_else(|| payload.downcast_ref::<String>().cloned());

        match kept {
            Some(kept) => Self { said, ..kept },
            None => Self {
                said,
                at: None,
                compiling: None,
                frames: None,
            },
        }
    }

    /// What `work` answers, or the panic it stopped on, which no hook of these tells: for a thread that works for another, which raises it ([`CompilerFault::raise`]).
    ///
    /// Unwind safety is the caller's to state: what `work` could leave half-written is read by nobody after it stopped, or whole wherever a panic strikes.
    pub fn kept<T>(work: impl FnOnce() -> T) -> Result<T, Self> {
        let before = KEEPS.replace(true);
        let ended = catch_unwind(AssertUnwindSafe(work));
        KEEPS.set(before);

        ended.map_err(|panicked| Self::caught(&*panicked))
    }

    /// Stop this thread on the panic another handed over, which is told as it was met there. One whose place nobody knows was seen by no hook of these, and so told already by the one that stood: it is told no more.
    pub fn raise(self) -> ! {
        match self.at {
            Some(_) => panic_any(self),
            None => resume_unwind(Box::new(self)),
        }
    }

    /// The report a panic is told in, under `compiler fault`, which tags nothing else: what it said, where it stopped, what it was compiling, and whose it is.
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
        let report = match &self.compiling {
            Some(what) => report.stating(format!("it was compiling {what}")),
            None => report,
        };

        report.stating(DEFECT_LINE)
    }
}
