use {
    super::{
        BundledPlugin, DEFECT, Lift, Lower, Plugin, Raised, Replied, Reply, Stop, Unlinked,
        bool_of, filled, raised, raised_defect,
    },
    curios_abi::{
        Answer, Answered, Carrier, ENTRY, Failure, ForeignFunction, ForeignStore, Handle, HostOp,
        HostOps, LANE_IN, Mode, Namespace, PANIC, Refusal, RowReply, RunAs, SerialFlow, SerialOp,
        SerialParity, Settled, StdioMode, TEST_REPORT, WireReturn, WireType, for_each_host_op,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeSet, HashMap, hash_map::Entry},
        convert::Infallible,
        error::Error,
        fmt, mem, panic,
        sync::{Arc, LazyLock, Mutex, OnceLock, PoisonError, Weak, mpsc},
        thread,
    },
    wasmtime::{
        AnyRef, ArrayRefPre, ArrayType, Caller, Collector, Config, Engine, FieldType, FuncType,
        GcHeapOutOfMemory, HeapType, Linker, Module, Mutability, RefType, Rooted, StorageType,
        Store, StoreLimits, StoreLimitsBuilder, Trap, Val, ValType, WasmFeatures,
        wasmparser::{Parser, Payload},
    },
};

#[cfg(test)]
mod tests;

mod turns;
use turns::*;

/// Reject a malformed module, against the same engine that will run it.
///
/// Here rather than in the crate that links a compiler: validation is a wasmparser pass over the bytes, not a compilation, so a build with no backend can decide it. That is what lets the check live beside the engine whose feature set decides what counts as valid.
///
/// Returns the failure as a `String`; callers are free to treat a refusal as fatal, and `curios` does.
pub fn validate(engine: &Engine, bytes: &[u8]) -> Result<(), String> {
    Module::validate(engine, bytes).map_err(|error| error.to_string())
}

/// The names `bytes` exports, for a caller describing a module it is about to pin, or why `engine` admits no such module.
///
/// **Validated and read, never compiled.** A module's leading magic says only what it claims to be; that it validates says it is one, so a fetch that saved something else reports what is wrong with it rather than an empty list. Compiling would say one thing more, that the backend makes code of it, at many times the cost of validating it, and what runs the module compiles it and refuses it then.
pub fn module_exports(engine: &Engine, bytes: &[u8]) -> Result<Vec<String>, String> {
    validate(engine, bytes)?;

    let mut names = Vec::new();
    for payload in Parser::new(0).parse_all(bytes) {
        if let Payload::ExportSection(exports) = payload.map_err(|error| error.to_string())? {
            for export in exports {
                names.push(export.map_err(|error| error.to_string())?.name.to_string());
            }
        }
    }

    Ok(names)
}

/// The stack a module's calls nest on, in bytes.
const GUEST_STACK: usize = 8 << 20;

/// The heap a program may grow to, in bytes, of which it holds at most half at once, the collector copying what is alive from one half to the other: the bound every store states to the engine ([`Guest`]), so a program whose live set grows without end stops on the engine's own refusal to grow it. The decision and its reason are this crate's `README.md`, "The heap is sized ahead of its churn".
pub const GUEST_HEAP: usize = 4 << 30;

/// What a program's store holds beside its instances: the bound its heap, and each memory a module declares, may grow to, which the engine asks of the store's limiter before it grows one; and what allocates each array the wire crosses as, made once a store, since making one registers its type with the store.
pub struct Guest {
    limits: StoreLimits,
    /// The code the program asked to exit with, the first standing: the run ends with it where the program next waits, past the cancel of what it waits in.
    exit_asked: Option<u8>,
    /// Empty only inside [`guest_store`], the one place a store is made: an allocator is a store's, so it is made once the store is.
    arrays: Option<Arc<Arrays<ArrayRefPre>>>,
}

impl Guest {
    /// A store's data whose heap grows to `heap` bytes and no further.
    pub(crate) fn bounded(heap: usize) -> Self {
        Self {
            limits: StoreLimitsBuilder::new().memory_size(heap).build(),
            exit_asked: None,
            arrays: None,
        }
    }

    /// Ask the run to exit with `code`, unless an exit was asked already: the code that stands.
    pub(crate) fn ask_exit(&mut self, code: u8) -> u8 {
        *self.exit_asked.get_or_insert(code)
    }

    pub(crate) fn exit_asked(&self) -> Option<u8> {
        self.exit_asked
    }

    /// What allocates each array the wire crosses as in this store, shared, so that an allocation borrows the store beside it.
    pub(crate) fn arrays(&self) -> Arc<Arrays<ArrayRefPre>> {
        Arc::clone(
            self.arrays
                .as_ref()
                .expect("`guest_store` makes a store's allocators with it"),
        )
    }
}

/// A store against `engine` whose heap grows to `heap` bytes and no further: every store a module runs in.
pub fn guest_store(engine: &Engine, heap: usize) -> Store<Guest> {
    let mut store = Store::new(engine, Guest::bounded(heap));
    store.limiter(|guest| &mut guest.limits);
    let arrays = array_types(engine).allocators(&mut store);
    store.data_mut().arrays = Some(Arc::new(arrays));

    store
}

/// What a host operation still has to run in when a module calls it from its deepest frame. The engine checks its limit where a module is entered and where it calls, never inside a host operation, so one called from the last frame the limit allows runs past it, and the thread has this much there.
const HOST_RESERVE: usize = 16 << 20;

/// The threads that wait for a guest to end, each by what asks it to wake ([`wake_joining`]), which its guest holds for as long as it runs.
static JOINING: Mutex<Vec<Weak<mpsc::Sender<mpsc::Sender<Infallible>>>>> = Mutex::new(Vec::new());

/// Have every thread that waits for a guest to end wake, and return once each has: a thread that wakes first runs the handler of each signal it was given, so by then it has. One whose guest has ended is not asked, and where there is none to ask this returns at once.
pub fn wake_joining() {
    let (word, words) = mpsc::channel();
    for joining in JOINING
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .iter()
        .filter_map(Weak::upgrade)
    {
        // One that never got to wait, its guest's thread refused, drops the word unread.
        let _ = joining.send(word.clone());
    }
    drop(word);

    // Nothing is ever sent: each thread drops the word it is handed, and the wait ends with the last of them.
    let _ = words.recv();
}

/// Run `enter` on a thread whose stack is a module's, and answer what it answers.
///
/// **Every entry into a module goes through here**, because the engine's limit bounds a stack and reserves none: where the thread's own stack ends first, the process aborts with no trap. So the limit [`shared_engine`] sets and the stack this thread is built with are one constant, and no caller's thread — a system's main thread, a test's two mebibytes — is what a module runs on. A panic on the thread reaches the caller as itself.
///
/// **The caller's recorder goes with it** (`curios_tracing::heard`), so a recorder set for the caller's thread alone hears what the module does, its host calls among it.
///
/// **The caller's thread does nothing meanwhile but wake when it is asked to** ([`wake_joining`]).
pub fn on_guest_stack<T: Send>(enter: impl FnOnce() -> T + Send) -> Result<T, Stop> {
    let enter = curios_tracing::heard(enter);
    let (asks, asked) = mpsc::channel();
    let asks = Arc::new(asks);
    {
        let mut joining = JOINING.lock().unwrap_or_else(PoisonError::into_inner);
        joining.retain(|asks| asks.strong_count() > 0);
        joining.push(Arc::downgrade(&asks));
    }

    thread::scope(|scope| {
        let guest = thread::Builder::new()
            .name("guest".to_owned())
            .stack_size(GUEST_STACK + HOST_RESERVE)
            .spawn_scoped(scope, move || {
                // Let go as the guest ends, by a panic as by a return, which ends its caller's wait.
                let _asks = asks;
                enter()
            })
            .map_err(|error| {
                Stop::of(
                    "host failure",
                    format_args!("the program's stack could not be reserved: {error}"),
                )
            })?;

        for word in asked {
            drop(word);
        }

        match guest.join() {
            Ok(answer) => Ok(answer),
            Err(payload) => panic::resume_unwind(payload),
        }
    })
}

/// Whether the engine writes `/tmp/perf-<pid>.map`, the map a sampling profiler names the guest's emitted functions by.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GuestMap {
    /// No map: what a run nobody profiles writes.
    Unwritten,
    /// The map, each module's functions written to it as the engine compiles or reads the module back: what `--profile` asks.
    Written,
}

/// The process's choice of [`GuestMap`], made once, by whoever runs the engine, before its first use.
static CHOSEN: OnceLock<GuestMap> = OnceLock::new();

/// Start the one wasm engine of the process, with its guest map or without: the process's entry chooses, `curios`'s `main` as `--profile` says, the launcher's without, a test's without, and nothing uses the engine before it is started ([`shared_engine`]).
///
/// The engine is built at its first use, which a command that runs no module never reaches. Started again with the same choice it is started already; with the other it is refused, since the engine is built once.
pub fn start_engine(map: GuestMap) -> Result<(), String> {
    let chosen = *CHOSEN.get_or_init(|| map);

    match chosen == map {
        true => Ok(()),
        false => Err(format!(
            "the engine is started with the guest's map {}, and is built once",
            match chosen {
                GuestMap::Written => "written",
                GuestMap::Unwritten => "unwritten",
            }
        )),
    }
}

/// The WebAssembly features the engine compiles and runs modules with: Wasm 3.0, which holds the garbage collection, typed function references and tail calls the emitted modules are written in, less the shared memory of `threads`, and with wide arithmetic, as Wasmtime turns them on for Cranelift with no feature of its own linked.
const FEATURES: WasmFeatures = WasmFeatures::WASM3
    .difference(WasmFeatures::THREADS)
    .union(WasmFeatures::WIDE_ARITHMETIC);

/// The one wasm engine for the whole process, as [`start_engine`] chose it, built at the first ask; asked before any start, it panics, naming the start. Building an `Engine` is expensive in a build that links Cranelift, whose backend it stands up, so it is created once, at its first ask, and shared; `Engine` is `Send + Sync` (internally reference-counted), so a `static` is sound and a clone is cheap.
///
/// **Asked for once, where a command first needs it, and handed down.** A machine can refuse Wasmtime an engine, which no invariant of ours rules out, so the ask answers a refusal as `host failure`, naming why, and whoever asks says it. What builds on the engine takes it from its caller, and what holds a store or a module reads it off that, so every module, store and type is created against the one engine, and nothing below the ask looks the engine up.
///
/// **Every setting a module's machine code records is stated here, and none is left to what the build links.** Wasmtime defaults its WebAssembly features, its concurrency support and its collector from the Cargo features it was compiled with, and Cargo compiles it once an invocation with every feature any package of that invocation asks. The compiler and the launcher are two builds of this engine, the launcher's alone in its invocation, and the launcher refuses machine code recorded with a setting it lacks: left to the build, a compiler built beside a package asking for Wasmtime's `component-model`, as the bench's WASI runner does, wrote executables no launcher would start.
pub fn shared_engine() -> Result<&'static Engine, Stop> {
    static ENGINE: LazyLock<Result<Engine, String>> = LazyLock::new(|| {
        let map = *CHOSEN
            .get()
            .expect("the engine is used before it is started: `start_engine` comes first");
        let mut config = Config::new();
        config.wasm_features(WasmFeatures::all(), false);
        config.wasm_features(FEATURES, true);
        config.concurrency_support(false);
        // The copying (semi-space) collector: bump-allocation with an in-wasm fast path, so `struct.new`/`array.new` do not round-trip through the `gc_alloc_raw` libcall the deferred-reference-counting collector would require.
        config.collector(Collector::Copying);

        // Thirty-two mebibytes: the decision and its reason are this crate's `README.md`, "The heap is sized ahead of its churn", and the figures and their retake recipes live with `chain_collection_decomposition`, `spines_collection_decomposition` and `spines_key_width_measurements`.
        config.gc_heap_initial_size(32 * 1024 * 1024);

        // Eight mebibytes: the decision and its reason are this crate's `README.md`, "A module runs on a stack of its own". The limit bounds a stack and reserves none, so [`on_guest_stack`] is where a thread that has it is built. The engine refuses a limit past the stack it would give an asynchronous call, which nothing here makes, so that size is stated as what the thread has.
        config.max_wasm_stack(GUEST_STACK);
        config.async_stack_size(GUEST_STACK + HOST_RESERVE);

        // Where the map is asked, symbolicate emitted code for a sampling profiler: wasmtime writes `/tmp/perf-<pid>.map`, which `samply` and `perf` read to attribute samples to the `$func/<N>$hint` names `curios-emit` emitted. Without it every sample landing in emitted wasm resolves to a bare address, or symbolicates into an unrelated host function's prologue.
        //
        // This is the guest-side half of `--profile`, so one ask profiles both ends of a compile-and-run. It selects how compiled code is registered with the host rather than how it is compiled, and no compatibility hash reads it, so a `.cwasm` produced without it still deserializes against an engine built with it.
        if map == GuestMap::Written {
            config.profiler(wasmtime::ProfilingStrategy::PerfMap);
        }

        Engine::new(&config).map_err(|error| error.to_string())
    });

    ENGINE.as_ref().map_err(|why| {
        Stop::of(
            "host failure",
            format_args!("the machine refuses the engine: {why}"),
        )
    })
}

/// One `T` for each array the wire crosses as, every one of them mutable: its type, which is the engine's ([`array_types`]), or what allocates it, which is a store's ([`Guest`]).
pub struct Arrays<T> {
    /// A `Bytes`, an array of `i8`, alone or as an element of a list of them.
    pub bytes: T,
    /// A list of references, an array of `(ref null any)`, the guest's `$elems`.
    pub elems: T,
    /// A list of `Nat` or `Int`, an array of `i64`, the guest's `$longs`: the guest narrows each element on the way out and boxes each on the way back, as it does a scalar.
    pub longs: T,
    /// A list of `Bool`, an array of `i32`, a word an element, the guest's `$words`.
    pub words: T,
}

impl Arrays<ArrayType> {
    /// What allocates each of these in `store`, which each type is registered with as its allocator is made.
    fn allocators(&self, store: &mut Store<Guest>) -> Arrays<ArrayRefPre> {
        let mut allocator =
            |array_type: &ArrayType| ArrayRefPre::new(&mut *store, array_type.clone());

        Arrays {
            bytes: allocator(&self.bytes),
            elems: allocator(&self.elems),
            longs: allocator(&self.longs),
            words: allocator(&self.words),
        }
    }
}

/// The type of each array the wire crosses as, which a lowering allocates under and an import is typed by: registered with `engine` once, beside it, since making a type takes the registry's lock and memory each time. The process has one engine, [`shared_engine`]'s, so the types registered at the first call are every caller's.
pub fn array_types(engine: &Engine) -> &'static Arrays<ArrayType> {
    static TYPES: OnceLock<(Engine, Arrays<ArrayType>)> = OnceLock::new();

    let (registered, types) = TYPES.get_or_init(|| {
        let array = |element| ArrayType::new(engine, FieldType::new(Mutability::Var, element));

        let types = Arrays {
            bytes: array(StorageType::I8),
            elems: array(StorageType::ValType(ValType::Ref(RefType::new(
                true,
                HeapType::Any,
            )))),
            longs: array(StorageType::ValType(ValType::I64)),
            words: array(StorageType::ValType(ValType::I32)),
        };

        (engine.clone(), types)
    });
    assert!(
        Engine::same(registered, engine),
        "the process has one engine, and the array types are registered with it"
    );

    types
}

/// The wasmtime type of one host import, derived from its `WireSignature`: each type as the carrier `WireType::carrier` states, which is the statement `curios-emit` types the module's import section by, and wasmtime validates the two against each other at instantiation. A scalar is the raw number, and the guest boxes a result; an array carrier is this engine's own registration of the payload type the emitter declares (`bytes_sub_type`, `longs_sub_type`, `words_sub_type`, `elems_sub_type`).
fn host_func_type(engine: &Engine, function: &ForeignFunction) -> FuncType {
    let signature = function.signature();

    wire_func_type(
        engine,
        &signature.imported_params(),
        &signature.imported_results(),
    )
}

/// [`host_func_type`] over the wire types alone: what an import that takes `params` and answers `results` is typed as.
pub fn wire_func_type(engine: &Engine, params: &[WireType], results: &[WireType]) -> FuncType {
    // An option admits null, which is how `none` crosses.
    let array_ref = |wire_type: &WireType, array_type: &ArrayType| {
        ValType::Ref(RefType::new(
            wire_type.admits_null(),
            HeapType::ConcreteArray(array_type.clone()),
        ))
    };
    let arrays = array_types(engine);
    // Raw in both directions: a host hands back a number and the guest boxes it, so nothing here needs to know a layout curios-emit defines.
    let val_type = |wire_type: &WireType| match wire_type.carrier() {
        Carrier::I64 => ValType::I64,
        Carrier::I32 => ValType::I32,
        Carrier::F64 => ValType::F64,
        Carrier::Bytes => array_ref(wire_type, &arrays.bytes),
        Carrier::Longs => array_ref(wire_type, &arrays.longs),
        Carrier::Words => array_ref(wire_type, &arrays.words),
        Carrier::Elems => array_ref(wire_type, &arrays.elems),
        Carrier::Any => ValType::Ref(RefType::new(true, HeapType::Any)),
    };

    FuncType::new(
        engine,
        params.iter().map(val_type).collect::<Vec<_>>(),
        results.iter().map(val_type).collect::<Vec<_>>(),
    )
}

/// A type-erased implementation of one import: the closure wasmtime calls, already wrapped in its [`Lift`] and [`Reply`] plumbing.
pub type Trampoline =
    Arc<dyn Fn(&mut Caller<'_, Guest>, &[Val], &mut [Val]) -> wasmtime::Result<()> + Send + Sync>;

/// Ask an answer for its reply to a call's operands: written into the call's results at once, or the future of one handed back for the host to file.
type Ask = Arc<
    dyn Fn(&mut Caller<'_, Guest>, &[Val], &mut [Val]) -> wasmtime::Result<Option<Answer>>
        + Send
        + Sync,
>;

/// Write what a filed future of an answer settled with into the results of the call that asks for it again.
type Settle =
    Arc<dyn Fn(&mut Caller<'_, Guest>, Settled, &mut [Val]) -> wasmtime::Result<()> + Send + Sync>;

/// The span each call of the host opens, grouped by its row, from the closure's entry to its return.
pub const HOST_CALL: &str = "host::call";

/// The part of [`HOST_CALL`] that reads a call's operands out of the guest.
pub const HOST_LIFT: &str = "host::lift";

/// The part of [`HOST_CALL`] that is the host's answer.
pub const HOST_ANSWER: &str = "host::answer";

/// The part of [`HOST_CALL`] that writes the reply back into the guest.
pub const HOST_LOWER: &str = "host::lower";

/// How an answer is entered: asked once a call's operands are lifted, and, where it handed back a future, settled from what the future came to.
#[derive(Clone)]
pub struct Entered {
    ask: Ask,
    settle: Settle,
}

impl Entered {
    /// An answer `trampoline` gives at once, which settles nothing.
    pub fn now(trampoline: Trampoline) -> Self {
        Self {
            ask: Arc::new(move |caller, params, results| {
                trampoline(caller, params, results).map(|()| None)
            }),
            settle: Arc::new(|_, _, _| {
                Err(raised_defect(
                    "the call asks again for an answer given at once",
                ))
            }),
        }
    }

    /// An answer whose reply `R` comes when `ask` says: the reply it writes at once, or the future of one, which settles as `R` and is written by `reply`.
    fn of<R: Send + 'static>(
        ask: impl Fn(&mut Caller<'_, Guest>, &[Val], &mut [Val]) -> wasmtime::Result<Option<Answer>>
        + Send
        + Sync
        + 'static,
        reply: impl Fn(&mut Caller<'_, Guest>, R, &mut [Val]) -> wasmtime::Result<()>
        + Send
        + Sync
        + 'static,
    ) -> Self {
        Self {
            ask: Arc::new(ask),
            settle: Arc::new(move |caller, settled, results| {
                let settled = settled.downcast::<R>().map_err(|_| {
                    raised_defect("the call asks again for an answer another call left")
                })?;

                reply(caller, *settled, results)
            }),
        }
    }
}

/// `future`, as the host files it: what it comes to, its type erased.
fn filed<R: Send + 'static>(future: impl Future<Output = R> + Send + 'static) -> Answer {
    Box::pin(async move { Box::new(future.await) as Settled })
}

/// What a call comes back with, as the type of what answers it states: the wire types that cross, in order, or nothing ever.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Returned {
    Values(Vec<WireType>),
    Never,
}

impl Returned {
    /// What a declaration states of the same: its results' wire types, their labels being the guest's alone, or that its call does not return.
    pub(crate) fn declared(returns: &WireReturn) -> Self {
        match returns {
            WireReturn::Answers(results) => Returned::Values(results.types()),
            WireReturn::Never => Returned::Never,
        }
    }
}

/// The wire types of a list as a declaration writes them.
fn spelled(types: &[WireType]) -> String {
    types
        .iter()
        .map(WireType::to_string)
        .collect::<Vec<_>>()
        .join(", ")
}

impl fmt::Display for Returned {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Returned::Values(types) => write!(formatter, "({})", spelled(types)),
            Returned::Never => formatter.write_str("Never"),
        }
    }
}

/// What an answer takes and comes back with, as its implementation states them: what the link holds to the row.
#[derive(Clone)]
pub struct Stated {
    params: Vec<WireType>,
    returned: Returned,
}

impl Stated {
    /// What a row's own declaration states: what an answer resolved against the row itself crosses as.
    pub fn declared(function: &ForeignFunction) -> Self {
        let signature = function.signature();

        Self {
            params: signature.params.clone(),
            returned: Returned::declared(&signature.returns),
        }
    }
}

/// Answers by the name each row is declared under: the one registry a link reads, whoever filled it. An embedder's closures and a package's modules fill one ([`ForeignBindings`]) and a host's own methods another ([`host_rows`]), and nothing tells the two kinds of answer apart but which was asked first.
///
/// Each answer stands beside `T`, how it is entered: an [`Entered`] where a program is run, and nothing where its link is only checked ([`ForeignBindings::check`]). The comparison is the same code either way.
#[derive(Clone)]
pub struct Answers<T = Entered> {
    rows: HashMap<String, (Stated, T)>,
    /// The names answered more than once, in the order the second answer arrived: what the link refuses, since [`ForeignBindings::define`] refuses nothing.
    twice: Vec<String>,
}

impl<T> Default for Answers<T> {
    fn default() -> Self {
        Self {
            rows: HashMap::new(),
            twice: Vec::new(),
        }
    }
}

impl<T> Answers<T> {
    /// Record the answer to the row declared as `name`: what it states, and how it is entered.
    pub fn record(&mut self, name: String, stated: Stated, entered: T) {
        match self.rows.entry(name) {
            Entry::Occupied(taken) => self.twice.push(taken.key().clone()),
            Entry::Vacant(free) => {
                free.insert((stated, entered));
            }
        }
    }

    /// Refuse what these answers get wrong about the program whose rows are `foreigns`, whatever it imports: a row answered twice, and an answer under a name the program declares no row for, which would otherwise never be asked and never be missed.
    fn admit(&self, foreigns: &ForeignStore) -> Result<(), Unlinked> {
        if let Some(name) = self.twice.first() {
            return Err(Unlinked::of("duplicate answer").stating(format_args!(
                "`{name}` is answered twice by the bindings of this run"
            )));
        }

        match self
            .rows
            .keys()
            .filter(|name| foreigns.get(name).is_none())
            .min()
        {
            Some(name) => Err(Unlinked::of("unknown declaration")
                .stating(format_args!("a binding answers `{name}`"))
                .stating("the program declares no `foreign` of that name")),
            None => Ok(()),
        }
    }
}

impl Answers {
    /// Answer the row declared as `name` with a typed closure: its operands and its reply are the closure's own types, which the link holds to the row.
    fn answer<Li, Lo, F>(&mut self, name: String, f: F)
    where
        Li: Lift,
        Lo: Reply,
        F: Fn(Li) -> Lo + Send + Sync + 'static,
    {
        self.record(
            name,
            Stated {
                params: Li::shape(),
                returned: Lo::returned(),
            },
            Entered::now(Arc::new(move |caller, params, results| {
                f(Li::lift(caller, params)?).reply(caller, results)
            })),
        );
    }

    /// Answer the row declared as `name` with a typed closure whose reply comes later, as [`answer`](Self::answer) answers with one given at once.
    fn answer_later<Li, Lo, Fu, F>(&mut self, name: String, f: F)
    where
        Li: Lift,
        Lo: Lower + Send + 'static,
        Fu: Future<Output = Lo> + Send + 'static,
        F: Fn(Li) -> Fu + Send + Sync + 'static,
    {
        self.record(
            name,
            Stated {
                params: Li::shape(),
                returned: Lo::returned(),
            },
            Entered::of(
                move |caller, params, _| Ok(Some(filed(f(Li::lift(caller, params)?)))),
                |caller, reply: Lo, results| reply.reply(caller, results),
            ),
        );
    }

    /// Answer the host's row `op` with its method, `f`: at once or later, as the method's reply says.
    fn row<Li, Ro, F>(&mut self, op: HostOp, f: F)
    where
        Li: Lift,
        Ro: RowReply<Reply: Send + 'static>,
        F: Fn(Li) -> Ro + Send + Sync + 'static,
    {
        self.record(
            op.declared(),
            Stated {
                params: Li::shape(),
                returned: Replied::<Ro::Reply>::returned(),
            },
            // A call's three parts, each a span: its operands read out of the guest, the host's answer, and the reply written back, so what the crossing itself costs is the call's span less these.
            Entered::of(
                move |caller, params, results| {
                    let operands = profile!(HOST_LIFT => Li::lift(caller, params))?;
                    match profile!(HOST_ANSWER => f(operands).answered()) {
                        Answered::Now(reply) => profile!(
                            HOST_LOWER => Replied { op, reply }.reply(caller, results)
                        )
                        .map(|()| None),
                        Answered::Later(later) => Ok(Some(filed(later))),
                    }
                },
                move |caller, reply: Ro::Reply, results| {
                    profile!(
                        HOST_LOWER => Replied { op, reply }.reply(caller, results)
                    )
                },
            ),
        );
    }
}

/// What answers a program's rows ahead of the host: an embedder's closures and the modules a package declares, each for the row declared under a name. A run links *pull-based* — it walks the program's imports and defines exactly what the program demands, an answer here ahead of the host's own — so an import nothing answers is a clean, named refusal instead of a stranded wasmtime lookup.
///
/// Nothing is checked where an answer is recorded. What it is held to is the program's own declaration of the row, which the program carries ([`Compiled`]), so a disagreement is refused where the two meet, at the link, by one comparison for every answer.
#[derive(Clone, Default)]
pub struct ForeignBindings {
    answers: Answers,
    /// The modules resolved for the program, each instantiated into the program's own store where a run begins, and answering there the rows it was resolved for.
    modules: Vec<Arc<Plugin>>,
}

impl ForeignBindings {
    /// The modules resolved here as a bundle carries them, each as the machine code a launcher reads back, written out by `written`: writing machine code out is a compiler's operation, so the crate that links one supplies it. What was resolved and held to the program's rows is what travels, each module beside the answers it was held to: nothing is compiled a second time, no other module can stand in the executable for the one that was checked, and a claim on a row the program does not reach is left behind.
    pub fn bundled(&self, written: impl Fn(&MachineCode) -> Vec<u8>) -> Vec<BundledPlugin> {
        self.modules
            .iter()
            .map(|module| module.bundled(&written))
            .collect()
    }
}

impl ForeignBindings {
    /// Answer, ahead of the host, the rows `module` was resolved for.
    pub(crate) fn add_module(&mut self, module: Plugin) {
        self.modules.push(Arc::new(module));
    }

    /// No answers of one's own: every row the program reaches is left to the host, which answers the standard library's. Follow with one [`define`](Self::define) for each row to answer ahead of it.
    pub fn empty() -> Self {
        Self::default()
    }

    /// Answer the row declared as `name`, its fully qualified name (e.g. `/foo/double`), with a typed closure. The closure's operand and reply types state what it takes and comes back with, and a run refuses, naming the row, an answer that crosses otherwise than the program declares, one that names no row of the program, and a row answered twice.
    pub fn define<Li, Lo, F>(&mut self, name: &str, f: F)
    where
        Li: Lift,
        Lo: Reply,
        F: Fn(Li) -> Lo + Send + Sync + 'static,
    {
        self.answers.answer(name.to_string(), f);
    }

    /// Answer the row declared as `name`, as [`define`](Self::define) does, with a closure whose reply comes later: the future it hands back is filed with the host, polled where the row is called and again whenever it wakes, and the call suspends meanwhile, so the rest of the program runs on. The future does its waiting by being woken, so slow work runs elsewhere — [`blocking`](crate::blocking()) runs a blocking call on the runtime's pool, and an embedder's own runtime may run the rest — and the future only learns when it is done. A call dropped meanwhile drops the future.
    pub fn define_async<Li, Lo, Fu, F>(&mut self, name: &str, f: F)
    where
        Li: Lift,
        Lo: Lower + Send + 'static,
        Fu: Future<Output = Lo> + Send + 'static,
        F: Fn(Li) -> Fu + Send + Sync + 'static,
    {
        self.answers.answer_later(name.to_string(), f);
    }

    /// Whether an answer here stands for the row declared as `name`: an embedder's closure, or a module resolved for it.
    pub fn answers(&self, name: &str) -> bool {
        self.answers.rows.contains_key(name)
            || self
                .modules
                .iter()
                .any(|module| module.answers().any(|row| row.name() == name))
    }

    /// Link the program whose rows are `foreigns` as a run of `run`'s kind under this runtime's host would, entering nothing: every row is held to what stands to answer it — these bindings, then the rows the run answers itself, the host's and a test run's — by the comparison a run makes, and what a run would refuse where it begins is refused here. What writes an executable asks this first, since a launcher has these bindings and this host and no other.
    pub fn check(&self, foreigns: &ForeignStore, run: RunAs) -> Result<(), Unlinked> {
        let mut bindings = Answers::<()> {
            rows: self
                .answers
                .rows
                .iter()
                .map(|(name, (stated, _))| (name.clone(), (stated.clone(), ())))
                .collect(),
            twice: self.answers.twice.clone(),
        };
        for module in &self.modules {
            for row in module.answers() {
                bindings.record(row.name().to_string(), Stated::declared(row), ());
            }
        }
        bindings.admit(foreigns)?;

        let own = run_stated(run);
        for row in foreigns.iter() {
            answering(foreigns, &bindings, &own, row.name())?;
        }

        Ok(())
    }
}

/// What a run of `run`'s kind states of every row it answers itself, with nothing to enter: the host's ([`host_stated`]), and for a test run [`TEST_REPORT`] as it answers that row ([`reporting`]).
fn run_stated(run: RunAs) -> Answers<()> {
    let mut stated = host_stated();
    match run {
        RunAs::Program => {}
        RunAs::Test => {
            let mut reported = Answers::default();
            reporting(&mut reported, Arc::default());
            let (row, _) = reported
                .rows
                .remove(TEST_REPORT)
                .expect("a test run answers the row it reports through");
            stated.record(TEST_REPORT.to_string(), row, ());
        }
    }

    stated
}

/// Answer [`TEST_REPORT`], the row a test run answers itself beside the host's, into `records`: each record the test reports, in the order it reports them. The closure's own types state the row, which the link holds to the row the program is compiled with ([`test_report`](curios_abi::test_report)).
fn reporting(answers: &mut Answers, records: Arc<Mutex<Vec<Vec<u8>>>>) {
    answers.answer(TEST_REPORT.to_string(), move |record: Box<[u8]>| {
        records
            .lock()
            .expect("a test's records are kept by its one run")
            .push(record.into_vec());
    });
}

/// What this runtime's host states of every row it answers, with nothing to enter: the table's own signatures, which [`host_rows`] answers by.
fn host_stated() -> Answers<()> {
    let mut answers = Answers::default();

    for op in HostOp::ALL {
        let signature = op.signature();

        answers.record(
            op.declared(),
            Stated {
                params: signature.params.clone(),
                returned: Returned::declared(&signature.returns),
            },
            (),
        );
    }

    answers
}

/// The row the program declares as `name` and how its answer is entered: the first answer among `bindings`' and the host's, held to the row — the wire types it takes and what it comes back with. Who answers a row is decided here, by what stands to answer, and nothing in the program says which.
fn answering<'a, T>(
    foreigns: &'a ForeignStore,
    bindings: &'a Answers<T>,
    host: &'a Answers<T>,
    name: &str,
) -> Result<(&'a Arc<ForeignFunction>, &'a T), Unlinked> {
    let declared = foreigns.get(name).ok_or_else(|| {
        Unlinked::of("runtime refusal")
            .stating(format_args!(
                "the program imports `{name}`, which the rows it carries do not describe"
            ))
            .stating(DEFECT)
    })?;
    let ((stated, entered), answerer) = bindings
        .rows
        .get(name)
        .map(|answer| (answer, "a binding"))
        .or_else(|| host.rows.get(name).map(|answer| (answer, "this host")))
        .ok_or_else(|| {
            Unlinked::of("no implementation")
                .stating(format_args!("`{name}` is declared `foreign`"))
                .stating("no module answers it, and this host does not")
                .unanswered(name)
        })?;

    let signature = declared.signature();
    let returned = Returned::declared(&signature.returns);

    if signature.params != stated.params || returned != stated.returned {
        return Err(Unlinked::of("signature mismatch")
            .stating(format_args!("{answerer} answers `{name}`"))
            .stating(format_args!(
                "obtained: ({}) -> {}",
                spelled(&stated.params),
                stated.returned
            ))
            .stating(format_args!(
                "expected: ({}) -> {returned}",
                spelled(&signature.params)
            )));
    }

    Ok((declared, entered))
}

/// `entered`, the answer to the row declared as `name` that answers `results`, entered through the lane every row that returns carries (`curios_abi::LANE_IN`, `curios_abi::LANE_OUT`).
///
/// A first call hands the operands it declares to the answer, and a reply given at once goes back beside no token. A future of one is filed with `host`: the reply goes back where the host found it settled at once, and otherwise fillers go back beside the token it is filed under, which the call suspends on. A call that asks again with the token reads the reply back once it has settled, and fillers beside the token again until then; a token that names no answer the host holds refuses the call. A call that drops its token closes it, which drops the future, and answers fillers, as one that drops nothing does.
fn laned(
    name: &str,
    results: Vec<WireType>,
    entered: Entered,
    host: Arc<dyn HostOps + Send + Sync>,
) -> Trampoline {
    let name = name.to_string();

    Arc::new(move |caller, params, replies| {
        let (operands, lane) = params.split_at(params.len() - LANE_IN.len());
        let (reply, slot) = replies.split_at_mut(replies.len() - 1);
        let pending = Option::<Handle>::lift(caller, &lane[..1])?;
        let dropped = bool_of(lane[1].unwrap_i32())?;

        let settled = match (pending, dropped) {
            (None, false) => {
                (entered.ask)(caller, operands, reply)?.map(|answer| host.later(answer))
            }
            (Some(token), false) => match host.settled(token.clone()) {
                Ok(Some(settled)) => Some(Ok(settled)),
                Ok(None) => Some(Err(token)),
                Err(Refusal(why)) => {
                    return Err(raised("host failure", format_args!("{name}: {why}")));
                }
            },
            (token, true) => {
                if let Some(token) = token {
                    host.handle_close(token);
                }
                filled(caller, &results, reply)?;

                None
            }
        };

        let token = match settled {
            None => None,
            Some(Ok(settled)) => {
                (entered.settle)(caller, settled, reply)?;

                None
            }
            Some(Err(token)) => {
                filled(caller, &results, reply)?;

                Some(token)
            }
        };

        token.lower(caller, slot)
    })
}

/// Define the `ffi` import declared as `name` into `linker`, entered as [`answering`] finds it answered, and filing what it answers later with `host`.
fn link(
    linker: &mut Linker<Guest>,
    engine: &Engine,
    foreigns: &ForeignStore,
    bindings: &Answers,
    answers: &Answers,
    host: &Arc<dyn HostOps + Send + Sync>,
    name: &str,
) -> Result<(), Stop> {
    let (declared, entered) = answering(foreigns, bindings, answers, name)?;
    let trampoline = match &declared.signature().returns {
        WireReturn::Answers(results) => {
            laned(name, results.types(), entered.clone(), Arc::clone(host))
        }
        // A row that does not return carries no lane, so nothing can answer it later.
        WireReturn::Never => {
            let ask = Arc::clone(&entered.ask);
            let name = name.to_string();

            Arc::new(
                move |caller: &mut Caller<'_, Guest>, params: &[Val], results: &mut [Val]| {
                    // What answers a row is held to it where the two are linked, and a reply that comes later answers a row that returns.
                    match ask(caller, params, results)? {
                        None => Ok(()),
                        Some(_) => {
                            panic!("{name}: a call that does not return cannot be answered later")
                        }
                    }
                },
            ) as Trampoline
        }
    };

    // Each call a span grouped by its row, from the closure's entry to its return: what Wasmtime's entry and trampoline cost is the guest's time around it.
    let row = name.to_string();
    linker
        .func_new(
            Namespace::Ffi.as_str(),
            name,
            host_func_type(engine, declared),
            move |mut caller, params, results| {
                profile!(HOST_CALL, group = &row);
                trampoline(&mut caller, params, results)
            },
        )
        .unwrap_or_else(|error| {
            panic!("the linker refused `{name}`, defined once at its row's type: {error}")
        });

    Ok(())
}

/// Answer every row of the table under the name the standard library declares it by ([`HostOp::declared`]). Each import lifts its operands as the row types them, calls the method, and lowers the reply through [`Replied`], at once or once it has come. Generated from the rows it binds, so no row goes unanswered, none is answered twice, and no answer's types can differ from the row's.
macro_rules! declare_host_rows {
    ($(
        $(#[doc = $doc:literal])*
        $variant:ident: fn $name:ident($($p:ident: $t:ty),* $(,)?) -> $r:ty { $($contract:tt)* }
    )*) => {
        /// What `host` answers of the rows the standard library declares, whichever host it is: a row's answer is compiled here and once, and not again for each host a crate runs a program under.
        pub fn host_rows(host: &Arc<dyn HostOps + Send + Sync>) -> Answers {
            let mut answers = Answers::default();

            $(
                answers.row(HostOp::$variant, {
                    let host = Arc::clone(host);

                    move |($($p,)*): ($($t,)*)| host.$name($($p),*)
                });
            )*

            answers
        }
    };
}

for_each_host_op!(declare_host_rows);

/// A run ended with a code. Carried out of the wasm call as a trap so it unwinds cleanly; `instantiate` catches it and recovers the code, distinguishing a clean exit from a real trap. Made where a [`Termination`](curios_abi::Termination) reply is encoded, so a host method answering a row that does not return cannot return into the guest, and where the loop of turns carries out an exit asked, past the cancel it ran.
#[derive(Debug)]
pub struct ExitTrap(pub u8);

impl fmt::Display for ExitTrap {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "process exited with code {}", self.0)
    }
}

impl Error for ExitTrap {}

/// A refusal the emitted program raised through `sys.panic`: the message it handed over, carried out of the wasm call as a trap exactly as an exit is, and said where the run ends as `panic: …`, the sentence being the whole of the stop.
#[derive(Debug)]
struct PanicTrap(Vec<u8>);

impl fmt::Display for PanicTrap {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "panic: {}", String::from_utf8_lossy(&self.0))
    }
}

impl Error for PanicTrap {}

/// How a test program's run ended: returned, beside what its test reported through [`TEST_REPORT`] — each check that failed, one record a report, none where the test held — or by an exit, which reports nothing whatever its code, so no code is ever read as an outcome.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TestEnd {
    /// The entry returned, the test having reported these records, in order: the text `/std/Test` writes of one failure each, which the runner reads back.
    Returned(Vec<Vec<u8>>),
    /// The run ended with this code.
    Exited(u8),
}

/// How a program's run ended: its entry returned, or the run ended with a code: an exit it asked, a deadlock, or a row its embedder answered by ending it. What the entry hands back is the unit every program's description yields, which says nothing and is not read. A trap is neither, and is every run's error alike.
pub enum Finished {
    Returned,
    Exited(u8),
}

/// A module's machine code as this engine holds it: what a program is run from and what a declared module is linked from.
///
/// **Holding one is what makes instantiating safe, and making one is where the trust is taken.** Machine code read back from bytes is run on trust, since nothing can check that the bytes are a compiler's output. So there are two ways to one and no third: [`MachineCode::of`] takes the module a compiler made on [`shared_engine`], which is `curios-cranelift`'s to call since this crate links no compiler, and [`MachineCode::deserialize`] reads bytes back, its caller vouching for them.
#[derive(Clone)]
pub struct MachineCode(Module);

impl MachineCode {
    /// The machine code `module` is: an engine made it, so nothing is read back and nothing is vouched for.
    pub fn of(module: Module) -> Self {
        Self(module)
    }

    /// Read back a precompiled module: `.cwasm` bytes a compiler wrote out for this exact wasmtime version and engine configuration.
    ///
    /// # Safety
    ///
    /// `payload` must be unmodified output of this engine's compiler: `Module::deserialize` performs only light validation, so a foreign blob could execute arbitrary code. The keyword is what carries that obligation to each caller, which names its provenance where it takes it on — the launcher its own footer, the compiler what it filed in the project's cabinet.
    pub unsafe fn deserialize(engine: &Engine, payload: &[u8]) -> Result<Self, String> {
        // SAFETY: the caller's, restated in this function's contract — `payload` is our own precompiled output.
        unsafe { Module::deserialize(engine, payload) }
            .map(Self)
            .map_err(|error| error.to_string())
    }

    /// The engine's own module, for the crate that links a compiler to write out.
    pub fn module(&self) -> &Module {
        &self.0
    }
}

/// A program's machine code as this engine holds it, ready to run.
///
/// **Holding one is what makes a run safe.** The trust machine code read back from bytes is run on is taken once, where its [`MachineCode`] is made, and a run takes none: a program is either machine code a compiler's crate hands over ([`Compiled::of`]) or read back by [`Compiled::deserialize`], whose caller vouches for the bytes.
///
/// **It carries the rows it imports.** The machine code names each `ffi` import and types it by its carriers alone, which cannot tell a `Nat` from an `Int`: what an import is declared as lives in the compilation, and travels here beside the code, so a run holds whatever answers a row to that row's own declaration and no caller hands the rows over a second time.
pub struct Compiled {
    module: Module,
    foreigns: ForeignStore,
}

impl Compiled {
    /// The program `code` is, beside `foreigns`, the rows the compilation that emitted it handed back.
    pub fn of(code: MachineCode, foreigns: ForeignStore) -> Self {
        Self {
            module: code.0,
            foreigns,
        }
    }

    /// Read back a precompiled program beside `foreigns`, the rows the compilation that made it handed back.
    ///
    /// # Safety
    ///
    /// [`MachineCode::deserialize`]'s: `payload` must be unmodified output of this engine's compiler.
    pub unsafe fn deserialize(
        engine: &Engine,
        payload: &[u8],
        foreigns: ForeignStore,
    ) -> Result<Self, String> {
        // SAFETY: the caller's, restated in this function's contract — `payload` is our own precompiled output.
        unsafe { MachineCode::deserialize(engine, payload) }
            .map(|code| Self::of(code, foreigns))
            .map_err(|error| format!("failed to load wasm module: {error}"))
    }

    /// Run the program in a store whose heap grows to `heap` bytes, `bindings` answering its rows ahead of `host`'s and `waiter` waiting between its turns: what [`Compiled::run_to_code`] and [`Compiled::run_test`] run a program by.
    fn run_in(
        &self,
        heap: usize,
        bindings: ForeignBindings,
        host: Answers,
        waiter: Arc<dyn HostOps + Send + Sync>,
    ) -> Result<Finished, Stop> {
        instantiate(
            self.module.engine(),
            heap,
            &self.module,
            &self.foreigns,
            bindings,
            host,
            waiter,
        )
    }

    /// Run the program under `host`, returning the process exit code. Where the run ended with a code, that code: the first an exit asked, `0` included, `1` for a deadlock, or what an embedder's row ended it with. Where `main` returned, `0` once `host` has handed on what it still held of the writes to standard output and standard error, and what a `/std/print` that failed there ends with where it could not. `bindings` answers rows ahead of the host, a program's own `foreign` declarations among them (pass [`ForeignBindings::empty`] where the host answers every row the program reaches).
    pub fn run<H: HostOps + Send + Sync + 'static>(
        &self,
        host: H,
        bindings: ForeignBindings,
    ) -> Result<u8, Stop> {
        self.run_to_code(GUEST_HEAP, host, bindings)
    }

    /// [`Compiled::run`] in a store whose heap grows to `heap` bytes: a test asks for a bound of its own.
    pub(crate) fn run_to_code<H: HostOps + Send + Sync + 'static>(
        &self,
        heap: usize,
        host: H,
        bindings: ForeignBindings,
    ) -> Result<u8, Stop> {
        let host: Arc<dyn HostOps + Send + Sync> = Arc::new(host);
        let rows = host_rows(&host);

        match self.run_in(heap, bindings, rows, Arc::clone(&host))? {
            Finished::Exited(code) => Ok(code),
            Finished::Returned => last_output(&*host),
        }
    }

    /// [`Compiled::run`] for a program compiled as a test program, which answers [`TEST_REPORT`] itself beside the host's rows, into what this one run keeps, and returns how the run ended: returned with what its test reported, or exited.
    pub fn run_test<H: HostOps + Send + Sync + 'static>(
        &self,
        host: H,
        bindings: ForeignBindings,
    ) -> Result<TestEnd, Stop> {
        let host: Arc<dyn HostOps + Send + Sync> = Arc::new(host);
        let records = Arc::new(Mutex::new(Vec::new()));
        let mut answers = host_rows(&host);
        reporting(&mut answers, Arc::clone(&records));

        Ok(match self.run_in(GUEST_HEAP, bindings, answers, host)? {
            Finished::Returned => TestEnd::Returned(mem::take(
                &mut *records
                    .lock()
                    .expect("a test's records are kept by its one run"),
            )),
            Finished::Exited(code) => TestEnd::Exited(code),
        })
    }
}

/// What a shell reports for a process `SIGPIPE` ended, and what `/std/print` ends a program with where its reader has gone.
const READER_GONE: u8 = 141;

/// The code a program that returned ends with, once `host` has handed on what it still holds of the writes to standard output and then to standard error: `0`, or, at the first that is lost, what a `/std/print` that failed there ends with, [`READER_GONE`] and nothing said, or `1` once standard error is told which stream failed and why, a failure there discarded. A stream the program closed, or that `host` does not have, holds nothing.
fn last_output(host: &(dyn HostOps + Send + Sync)) -> Result<u8, Stop> {
    for (stream, name) in [
        (Handle::Stdout, "standard output"),
        (Handle::Stderr, "standard error"),
    ] {
        match flushed(host, &stream)? {
            Ok(()) | Err(Failure::Closed | Failure::NotFound) => {}
            Err(Failure::BrokenPipe) => return Ok(READER_GONE),
            Err(failure) => {
                let line = format!("{name} could not be written: {failure}\n");
                let _ = host.handle_write(Handle::Stderr, line.into_bytes().into());
                let _ = flushed(host, &Handle::Stderr)?;

                return Ok(1);
            }
        }
    }

    Ok(0)
}

/// What `host` answers a flush of `stream` once it no longer waits on the stream's reader. A system that refuses the wait refuses the run, as it does between turns.
fn flushed(
    host: &(dyn HostOps + Send + Sync),
    stream: &Handle,
) -> Result<Result<(), Failure>, Stop> {
    loop {
        match host.handle_flush(stream.clone()) {
            Err(Failure::WouldBlock) => {
                let watch = host.handle_watch(stream.clone(), false, true);
                let waited = host.wait(vec![watch.clone()]);
                host.handle_close(watch);
                waited.map_err(|refusal| Stop::of("host failure", refusal.0))?;
            }
            answered => return Ok(answered),
        }
    }
}

/// Instantiate `module` against `engine` in a store whose heap grows to `heap` bytes, wire up the host imports, and run its entrypoint, returning how it ended. `foreigns` holds the rows the module's `ffi` imports are declared as, `bindings` the answers a module or an embedder gives, `host` the ones the host gives itself, and `waiter` the host that waits between a suspending program's turns and files what a row answers later.
pub fn instantiate(
    engine: &Engine,
    heap: usize,
    module: &Module,
    foreigns: &ForeignStore,
    bindings: ForeignBindings,
    host: Answers,
    waiter: Arc<dyn HostOps + Send + Sync>,
) -> Result<Finished, Stop> {
    on_guest_stack(move || entered(engine, heap, module, foreigns, bindings, host, waiter))?
}

/// [`instantiate`], on the thread it is called on.
fn entered(
    engine: &Engine,
    heap: usize,
    module: &Module,
    foreigns: &ForeignStore,
    bindings: ForeignBindings,
    host: Answers,
    waiter: Arc<dyn HostOps + Send + Sync>,
) -> Result<Finished, Stop> {
    let mut store = guest_store(engine, heap);

    // A module is instantiated into the program's own store, ahead of the program, and answers its rows there beside an embedder's.
    let ForeignBindings {
        answers: mut bindings,
        modules,
    } = bindings;
    for module in &modules {
        module.instantiate(&mut store, &mut bindings)?;
    }
    bindings.admit(foreigns)?;

    let mut linker = Linker::new(engine);

    // The namespaces as the emitter spells them — `curios-abi`'s, read rather than restated, so the two ends of the wire cannot drift on the one string they link on.
    const SYS: &str = Namespace::Sys.as_str();
    const FFI: &str = Namespace::Ffi.as_str();

    // Pull-based linking: the module's own import section drives what gets defined, so only the functions the program calls are wired and a demand the registry cannot meet is a named error.
    let mut imported = BTreeSet::new();
    for import in module.imports() {
        // Each name is defined once: the compiler writes each import once, and a second one is the program and the runtime disagreeing.
        if !imported.insert((import.module(), import.name())) {
            return Err(Stop::defect(format_args!(
                "the program imports `{}.{}` more than once",
                import.module(),
                import.name()
            )));
        }
        match import.module() {
            SYS => match import.name() {
                // `panic` is the emitter's own refusal, `exit` with a message: the byte string it hands over is lifted as any `Bytes` operand is, and carried out as the trap the caller below renders.
                PANIC => {
                    let bytes_ref = ValType::Ref(RefType::new(
                        false,
                        HeapType::ConcreteArray(array_types(engine).bytes.clone()),
                    ));
                    let panic_type = FuncType::new(engine, [bytes_ref], []);

                    linker
                        .func_new(SYS, PANIC, panic_type, move |mut caller, params, _| {
                            let message = Box::<[u8]>::lift(&mut caller, params)?;

                            Err(wasmtime::Error::from(PanicTrap(message.into_vec())))
                        })
                        .unwrap_or_else(|error| {
                            panic!("the linker refused `{PANIC}`, defined once at its own type: {error}")
                        });
                }
                name => {
                    return Err(Stop::defect(format_args!(
                        "the program imports `{SYS}.{name}`, and `{SYS}` holds `{PANIC}` alone"
                    )));
                }
            },
            FFI => link(
                &mut linker,
                engine,
                foreigns,
                &bindings,
                &host,
                &waiter,
                import.name(),
            )?,
            namespace => {
                return Err(Stop::defect(format_args!(
                    "the program imports `{namespace}.{}`, and host imports live in `{SYS}` or `{FFI}`",
                    import.name()
                )));
            }
        }
    }

    // The imports' types are checked first, apart from what instantiating asks of the machine: an import the runtime defines at another type is the program and the runtime disagreeing, and a store that cannot be set up is the machine's refusal or a trap of the program's, as `stopped` reads either.
    let instance = linker
        .instantiate_pre(module)
        .map_err(|error| {
            Stop::defect(format_args!(
                "the program imports what the runtime does not define at the type it imports: {}",
                error.root_cause()
            ))
        })?
        .instantiate(&mut store)
        .map_err(|error| stopped(&error))?;

    let entry = instance
        .get_func(&mut store, ENTRY)
        .ok_or_else(|| Stop::defect(format_args!("the program exports no `{ENTRY}`")))?;
    // A program that can suspend answers turns, advanced until it yields; one that cannot answers what it yields at once.
    let ended = match entry.ty(&store).results().len() {
        1 => entry
            .typed::<(), Option<Rooted<AnyRef>>>(&store)
            .map_err(|error| Stop::defect(format_args!("`{ENTRY}` is no entry: {error}")))?
            .call(&mut store, ()),
        _ => run_turns(&mut store, &instance, entry, &*waiter),
    };

    match ended {
        Ok(_) => Ok(match store.data().exit_asked() {
            Some(code) => Finished::Exited(code),
            None => Finished::Returned,
        }),
        Err(error) => match error.downcast_ref::<ExitTrap>() {
            Some(ExitTrap(code)) => Ok(Finished::Exited(*code)),
            None => Err(stopped(&error)),
        },
    }
}

/// The stop of a program that asks for more than its heap may hold, whichever of the two refused it: the heap, or the size of one allocation.
fn heap_exhausted() -> Stop {
    Stop::of(
        "heap exhausted",
        "the program holds more at once than its heap may grow to",
    )
}

/// How `error` stopped the run, read off the root of the engine's chain: the program's own refusal, a stop a host operation raised, or the engine's trap, each said under the tag of its kind. The engine's display of a trap is its frames, which are the machine's and say nothing of the program.
fn stopped(error: &wasmtime::Error) -> Stop {
    if let Some(PanicTrap(message)) = error.downcast_ref::<PanicTrap>() {
        return Stop::of("panic", String::from_utf8_lossy(message));
    }
    if let Some(Raised(stop)) = error.downcast_ref::<Raised>() {
        return stop.clone();
    }
    if error.downcast_ref::<GcHeapOutOfMemory<()>>().is_some() {
        return heap_exhausted();
    }

    match error.downcast_ref::<Trap>() {
        // An array past what one allocation may hold is past what the heap may, refused by its size before the heap is asked.
        Some(Trap::AllocationTooLarge) => heap_exhausted(),
        Some(Trap::StackOverflow) => Stop::of(
            "stack exhausted",
            "the program's calls nested deeper than its stack holds",
        ),
        Some(Trap::UnreachableCodeReached) => Stop::of(
            "unreachable code",
            "the program reached a point it was compiled never to reach",
        ),
        Some(Trap::IntegerOverflow) => Stop::of("overflow", "an integer operation left its range"),
        Some(Trap::IntegerDivisionByZero) => {
            Stop::of("division by zero", "an integer was divided by zero")
        }
        // A trap no arm above names is one only a defect of Curios's own reaches: a null reference, a failed cast, an index past its array.
        Some(trap) => Stop::defect(trap),
        None => Stop::of("host failure", error.root_cause()),
    }
}
