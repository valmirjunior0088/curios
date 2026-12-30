//! Driving a wasm module by hand, without naming wasmtime.
//!
//! Instantiating a module and poking at its exports is what a *test* of an emitted module does — `curios-browser`'s bridge suite builds the JavaScript-side accessor module and round-trips bytes through it. That work needs `Store`, `Instance`, `Linker`, `Func`, `Val` and `Memory`, which no product code above this crate names, and exposing them for a test's sake would put wasmtime's vocabulary into a crate that has no other use for it.
//!
//! So this module hands out two opaque types instead. [`GuestValue`] carries a wasm value the caller reads only as an `i32` or an `i64`, and may hold without reading — which is what lets a test thread an opaque GC reference from one call into the next, the thing a scalar-only API could not express — and [`GuestInstance`] owns the store and the instance together, so no lifetime or borrow of wasmtime's escapes.
//!
//! **Behind `test-support`.** A test hands [`GuestInstance`] machine code the compiler's crate made, since this one links no backend. That it is a feature rather than `#[cfg(test)]` is not a stylistic choice — `cfg(test)` is set only while *this* crate is compiled as its own test harness, so a `cfg(test)` item is invisible to another crate's tests, which is exactly the case here.
//!
//! Calls are untyped, and deliberately: they type-check dynamically against the module's declared signatures, so a call succeeding *is* the assertion that the emitted shapes are right.
//!
//! It counts what the engine's collector does while a program runs: [`collected`] listens to the engine's own announcements, which are wasmtime's strings on wasmtime's channel, the `log` facade, and so are read here beside the pin that decides them. The facade is the process's and a record reaches it from whichever thread wrote it, which matters because the engine runs a module on a thread of its own: a listener bound to the calling thread hears nothing of a run.
//!
//! It starts the engine as every test does, with no map for a sampler ([`start_test_engine`]).
//!
//! And it holds the mock host the suites run programs against, [`MockHost`]: a host made of memory, whose disk, network and devices a test seeds and reads back, and which no build that ships runs a program under.
//!
//! And a terminal as a drawing that redraws in place writes to one, [`Screen`]: what the command line's live transcript is checked against, frame by frame and over a whole run.
//!
//! And a machine that starts no thread, [`starting_no_thread`], for what the host and the command line do on one.
//!
//! And a pseudo-terminal, [`pseudo_terminal`], which a test types on and reads as a terminal's window does.

#[cfg(test)]
mod tests;

mod mock_host;
pub use mock_host::{MockHost, MockHostBuilder, MockIo, SocketEvent};

mod screen;
pub use screen::Screen;

mod terminal;
pub use terminal::{
    ended_within, far_end, lead_session_on, pseudo_terminal, read_until, written_to,
};

use {
    super::*,
    curios_abi::HostOps,
    log::{LevelFilter, Log, Metadata, Record, set_logger, set_max_level},
    rustix::process::{Resource, Rlimit, getrlimit, setrlimit},
    std::{
        sync::{Mutex, Once},
        thread,
    },
    wasmtime::{Engine, Instance, Linker, Memory, Store, Val},
};

/// Start the engine as a test runs it, without the guest's map: what a test that reaches the engine asks first, since nothing uses the engine unstarted ([`start_engine`]).
pub fn start_test_engine() {
    start_engine(GuestMap::Unwritten)
        .expect("every test starts the engine without the guest's map, so none is refused");
}

/// What `work` answers while the system starts this process no thread, or `None`, `work` not run, where the limit does not hold it: a system may count no thread against it, and a user may be held to none. Which is asked of the system, by a thread, and not guessed from its name and the user's, since a user who is not root may be held to none as well. The limit is the whole process's, so nothing else a test needs a thread for runs beside `work`.
pub fn starting_no_thread<T>(work: impl FnOnce() -> T) -> Option<T> {
    // macOS lowers a user's maximum to what it grants one, whatever limit is set, and takes no higher one back: set once as it stands, the limit read is one it takes back.
    setrlimit(Resource::Nproc, getrlimit(Resource::Nproc)).expect("the limit is set as it stands");
    let whole = getrlimit(Resource::Nproc);
    let none = Rlimit {
        current: Some(0),
        maximum: whole.maximum,
    };

    setrlimit(Resource::Nproc, none).expect("the limit is lowered");
    let held = thread::Builder::new().spawn(|| ()).is_err();
    let answered = held.then(work);
    setrlimit(Resource::Nproc, whole).expect("the limit is raised again");

    answered
}

/// The engine as a test asks for it, started as [`start_test_engine`] starts it: what a test hands what builds on the engine.
pub fn test_engine() -> &'static Engine {
    start_test_engine();

    shared_engine().expect("the machine a test runs on gives it an engine")
}

/// One wasm value crossing into or out of a guest call, opaque by construction.
///
/// A test builds these from `i32`s and `i64`s and reads them back the same way, but it may also hold one it cannot interpret — a GC reference the guest minted — and pass it into a later call. That is the whole reason this is a type rather than an `i32`.
#[derive(Debug, Clone, Copy)]
pub struct GuestValue(Val);

impl GuestValue {
    pub fn from_i32(value: i32) -> Self {
        Self(Val::I32(value))
    }

    pub fn from_i64(value: i64) -> Self {
        Self(Val::I64(value))
    }

    /// The value as an `i32`, or `None` if the guest returned something else. Never panics: a wrong shape is a fact about the module under test, which is a thing to assert on rather than abort over.
    pub fn to_i32(self) -> Option<i32> {
        match self.0 {
            Val::I32(value) => Some(value),
            _ => None,
        }
    }

    /// The value as an `i64`, or `None` if the guest returned something else, as [`to_i32`](Self::to_i32) answers.
    pub fn to_i64(self) -> Option<i64> {
        match self.0 {
            Val::I64(value) => Some(value),
            _ => None,
        }
    }
}

/// An instantiated module together with the store it lives in, so neither escapes into a caller's signature.
pub struct GuestInstance {
    store: Store<Guest>,
    instance: Instance,
}

impl GuestInstance {
    /// Instantiate `code` against the shared engine — the same engine configuration a compiled program runs under, so the module is judged by the settings that will actually host it. Imports nothing: a module needing any is a mismatch this reports rather than papers over.
    pub fn instantiate(code: &MachineCode) -> Result<Self, String> {
        let engine = code.module().engine();
        let (store, instance) = on_guest_stack(|| {
            let mut store = guest_store(engine, GUEST_HEAP);

            Linker::new(engine)
                .instantiate(&mut store, code.module())
                .map(|instance| (store, instance))
                .map_err(|error| error.to_string())
        })
        .map_err(|stop| stop.to_string())??;

        Ok(Self { store, instance })
    }

    /// Call `export` with `args`, returning as many results as its signature declares, each reference among them rooted for as long as the instance lives, so that a later call takes it.
    ///
    /// The call is untyped, which is the point: wasmtime checks the arguments against the declared signature at the boundary, so a mismatched shape fails here rather than silently coercing.
    pub fn call(&mut self, export: &str, args: &[GuestValue]) -> Result<Vec<GuestValue>, String> {
        let function = self
            .instance
            .get_func(&mut self.store, export)
            .ok_or_else(|| format!("missing func export `{export}`"))?;

        let arity = function.ty(&self.store).results().len();
        let args = args.iter().map(|value| value.0).collect::<Vec<_>>();
        let mut results = vec![Val::I32(0); arity];

        let store = &mut self.store;
        on_guest_stack(|| {
            function
                .call(&mut *store, &args, &mut results)
                .and_then(|()| Val::ensure_all_rooted(store, &mut results))
                .map_err(|error| format!("calling `{export}`: {error}"))
        })
        .map_err(|stop| stop.to_string())??;

        Ok(results.into_iter().map(GuestValue).collect())
    }

    /// The size of the memory exported as `export`, in pages.
    pub fn memory_size(&mut self, export: &str) -> Result<u64, String> {
        let memory = self.memory(export)?;

        Ok(memory.size(&self.store))
    }

    /// Grow the memory exported as `export` by `pages`.
    pub fn memory_grow(&mut self, export: &str, pages: u64) -> Result<(), String> {
        let memory = self.memory(export)?;

        memory
            .grow(&mut self.store, pages)
            .map(|_| ())
            .map_err(|error| format!("growing `{export}`: {error}"))
    }

    pub fn memory_write(
        &mut self,
        export: &str,
        offset: usize,
        bytes: &[u8],
    ) -> Result<(), String> {
        let memory = self.memory(export)?;

        memory
            .write(&mut self.store, offset, bytes)
            .map_err(|error| format!("writing `{export}`: {error}"))
    }

    pub fn memory_read(
        &mut self,
        export: &str,
        offset: usize,
        into: &mut [u8],
    ) -> Result<(), String> {
        let memory = self.memory(export)?;

        memory
            .read(&self.store, offset, into)
            .map_err(|error| format!("reading `{export}`: {error}"))
    }

    fn memory(&mut self, export: &str) -> Result<Memory, String> {
        self.instance
            .get_memory(&mut self.store, export)
            .ok_or_else(|| format!("missing memory export `{export}`"))
    }
}

/// Where the engine says what its collector does, at trace level: one record as each collection begins, and one for each growth of the heap.
const GC_TARGET: &str = "wasmtime::runtime::store::gc";

/// How a record on [`GC_TARGET`] says a collection began.
const GC_BEGAN: &str = "Begin GC";

/// How one says a collection ended.
const GC_ENDED: &str = "End GC";

/// How one that says a collection ended says what it left alive, before the bytes.
const GC_LEFT: &str = "post-GC live-set size = ";

/// How one says the heap grew, before the bytes it grew by.
const GC_GREW: &str = "grew GC heap by ";

/// The bytes a record on [`GC_TARGET`] states after `words`, where it holds them: the engine spells them in hex, `-> grew GC heap by 0x8000000 bytes: new size is 0x10000000 bytes`.
fn stated_after(words: &str, message: &str) -> Option<u64> {
    let (_, told) = message.split_once(words)?;
    let hex = told.split_whitespace().next()?.strip_prefix("0x")?;

    u64::from_str_radix(hex, 16).ok()
}

/// What the engine's collector did during one operation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Collected {
    /// How many collections began.
    pub collections: usize,
    /// The bytes every collection copied, each what it left alive, from one half of the heap to the other: what collecting costs, which how often it ran does not say.
    pub copied: u64,
    /// The bytes the heap grew by, over every growth the engine announced: nought where it never grew.
    pub grown: u64,
}

/// What the engine has said of its collector since a count opened, where one is open.
static RECORDS: Mutex<Option<Vec<String>>> = Mutex::new(None);

/// The process's logger: it keeps what the engine says of its collector while a count is open and drops everything else unformatted.
struct CollectorRecorder;

impl Log for CollectorRecorder {
    /// Whatever the facade's level lets through: the level is raised only while a count is open.
    fn enabled(&self, _metadata: &Metadata<'_>) -> bool {
        true
    }

    fn log(&self, record: &Record<'_>) {
        // The target is compared before a message is formatted, because a collection-heavy run writes per-object trace records by the million on other targets, and materializing them would swamp both memory and the run.
        if record.target() != GC_TARGET {
            return;
        }

        if let Some(records) = RECORDS.lock().expect("the count's lock holds").as_mut() {
            records.push(record.args().to_string());
        }
    }

    fn flush(&self) {}
}

/// Run `operation` and report what the engine's collector did meanwhile, from the engine's own records, on whatever thread they were written.
///
/// The facade admits one logger for the process, so this one is installed where a count is first taken and stays, with the facade's level at `Off` between counts: a build that never counts pays nothing, and a process that counts pays one relaxed atomic load for each suppressed record. A count raises the level for its duration, which prices every record the engine writes, so a duration taken inside one is no timing. Counts are taken one at a time: the level and what the listener records are the process's.
pub fn collected<T>(operation: impl FnOnce() -> T) -> (T, Collected) {
    static INSTALL: Once = Once::new();
    static COUNTING: Mutex<()> = Mutex::new(());

    INSTALL.call_once(|| {
        set_max_level(LevelFilter::Off);
        set_logger(&CollectorRecorder)
            .expect("a process that counts collections has no other logger");
    });

    let _counting = COUNTING.lock().expect("the count's turn is held");
    *RECORDS.lock().expect("the count's lock holds") = Some(Vec::new());

    set_max_level(LevelFilter::Trace);
    let result = operation();
    set_max_level(LevelFilter::Off);

    let records = RECORDS
        .lock()
        .expect("the count's lock holds")
        .take()
        .unwrap_or_default();
    let collected = Collected {
        collections: records
            .iter()
            .filter(|message| message.contains(GC_BEGAN))
            .count(),
        copied: records
            .iter()
            .filter(|message| message.contains(GC_ENDED))
            .map(|message| {
                stated_after(GC_LEFT, message)
                    .expect("the engine names the bytes a collection left alive in hex")
            })
            .sum(),
        grown: records
            .iter()
            .filter(|message| message.contains(GC_GREW))
            .map(|message| {
                stated_after(GC_GREW, message)
                    .expect("the engine names the bytes its heap grew by in hex")
            })
            .sum(),
    };

    (result, collected)
}

/// Run `compiled` under `host` in a store whose heap grows to `heap` bytes and no further, where [`Compiled::run`] gives it the bound every program has: what a program whose live set grows without end meets, met at a size a test can reach.
pub fn run_within_heap<H: HostOps + Send + Sync + 'static>(
    compiled: &Compiled,
    host: H,
    heap: usize,
) -> Result<u8, Stop> {
    compiled.run_to_code(heap, host, ForeignBindings::empty())
}
