//! A WebAssembly module supplying a program's own `foreign` declarations, and the bindings it becomes.
//!
//! **The marshalling is host-side, and that is the whole design.** A guest `Bytes` is a wasm-GC array; a plugin compiled from C, Rust or Zig holds its bytes in linear memory and knows nothing of GC. Nothing compiles those languages to wasm-GC today, so the two representations have to meet somewhere, and the host is where both are already in hand: `Lift` reads the guest's array into a `Vec<u8>`, this module writes that into the plugin's memory through the plugin's own allocator, and the result comes back the same way. Neither module learns the other's representation.
//!
//! **Nothing is supplied to a plugin, so a plugin that imports is refused** — before instantiation, naming all of its imports rather than whichever one a `LinkError` reached first. With nothing to reach, a plugin can compute and nothing else, which is a stronger guarantee than a native library could offer and the reason this is a wasm module rather than a shared object.
//!
//! **That refusal is a floor, not a ceiling, and the import list is where the ceiling would rise.** A module's imports are exactly the interface through which one payload could ask another for what it exports — which is how wasm composition works generally, and what would let several already-compiled modules share a library between them instead of each carrying a copy. Refusing by *naming what was demanded* is chosen with that in mind: the day some demands can be answered, this narrows to the ones that cannot, and no mechanism has to be invented to replace a blanket no.
//!
//! **One instance per `[foreign]` row of a manifest, not per module.** Two packages naming one module by its hash get one instance each, so a plugin holding state in its memory cannot have it observed or corrupted across a package boundary. Identical bytes cost an instantiation twice, which is cheap beside the confusion of shared mutable memory nobody declared.
//!
//! **An instance lives in the store of the program that calls it.** A module is resolved once — compiled or read back, refused if no plugin can be made of it, each export held to the declaration it answers — and instantiated where a program is run, in that program's own store, ahead of the program itself. It is still an instance and a memory of its own, which the program cannot name; what the two share is the engine's accounting, so the stack limit set where the program is entered bounds a module's frames too, and a recursion with no end inside one stops on the engine's trap wherever in the program it was called from. A store of its own would be handed the whole limit again below the frame that called it, of a stack that holds it once.
//!
//! The ABI is the raw one every wasm toolchain already emits: a scalar crosses as itself, a byte string as a `(ptr, len)` pair into the plugin's memory, and a byte-string result comes back as the same pair through wasm's multi-value return. A plugin exports its `memory` and an allocator where a row it answers crosses through them — the memory where a row takes or answers a byte string or answers several results, the allocator where a row takes a byte string or answers more than one scalar, its name saying which convention that answer follows — and a plugin answering scalars alone exports neither; what the allocator is called and what it takes are [`ALLOC`] and [`REALLOC`].

use {
    super::{
        Answers, BundledPlugin, Came, ForeignBindings, Guest, Linking, MachineCode, Single, Stated,
        Stop, Unlinked, came, crossed_as, filled, given_at_once, laned, made_from, raised,
    },
    curios_abi::{ForeignFunction, ForeignStore, WireReturn, WireType},
    std::{collections::BTreeMap, fmt, sync::Arc},
    wasmtime::{Caller, ExternType, Func, Linker, Memory, Module, Store, TypedFunc, Val},
};

/// The allocator a plugin exports, by the name every raw-ABI toolchain gives it: bytes in, an offset into the plugin's own memory out.
///
/// Nothing is freed. A plugin is instantiated once per `[foreign]` row of a manifest and lives as long as the run, so a call's scratch is reclaimed when the run ends — and a `dealloc` the plugin may also export is deliberately not called, because pairing allocations across a boundary whose far side may have panicked is a way to corrupt a heap rather than to save one.
const ALLOC: &str = "alloc";

/// The memory a plugin exports, through which every byte string crosses.
const MEMORY: &str = "memory";

/// One module a package declared, with what it answers.
///
/// Spelled here rather than taken from `curios-package`, which sits above this crate: what the runtime needs is bytes and a mapping, and naming the manifest type would put a package model under the launcher.
pub struct DeclaredModule {
    /// The package whose manifest declared the row, for a refusal to name.
    pub package: String,
    /// The row's own name, likewise.
    pub name: String,
    /// The module itself as machine code: compiled where its manifest row was read, already accepted against its hash, or read back from the bundle that carries it.
    pub code: MachineCode,
    /// The export of it that answers each declaration, as `fully qualified name -> export`: keyed by what is answered, so a module states one export a declaration.
    pub answers: BTreeMap<String, String>,
}

/// The allocator of a module that follows the canonical ABI, by the name that ABI gives it: the old offset and size, an alignment and the new size in, an offset out.
const REALLOC: &str = "cabi_realloc";

/// Which conventions a module's exports follow, as the name of the allocator it exports says.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Convention {
    /// The module exports [`ALLOC`], whose conventions [`Allocator::Own`] states.
    Own,
    /// The module exports [`REALLOC`], whose conventions [`Allocator::Canonical`] states.
    Canonical,
}

/// How a module hands out the memory a byte string crossing to it is written in, which is also which conventions its exports follow.
#[derive(Clone)]
enum Allocator {
    /// [`ALLOC`]: a size in, an offset out. Its byte-string result is the `(ptr, len)` pair of a multi-value return, and it answers one result or none.
    Own(TypedFunc<u32, u32>),
    /// [`REALLOC`]. A result that is no single scalar comes back as one pointer to an area holding each field as the canonical ABI lays it out, released through the export's post-return — the shape a bindings generator emits for a core module, so a module built from generated bindings is linked as it is.
    Canonical(TypedFunc<(u32, u32, u32, u32), u32>),
}

/// The core types of a function, as a refusal spells them: its parameters, then its results.
type Spelled = (Vec<String>, Vec<String>);

/// A module's export named `name`, if it is a function, as its core types.
fn exported(module: &Module, name: &str) -> Option<Spelled> {
    match module.get_export(name)? {
        ExternType::Func(function) => Some((
            function.params().map(|slot| slot.to_string()).collect(),
            function.results().map(|slot| slot.to_string()).collect(),
        )),
        _ => None,
    }
}

/// `slots` as owned strings, for comparing against what a module exports.
fn spelled(slots: &[&str]) -> Vec<String> {
    slots.iter().map(|slot| slot.to_string()).collect()
}

/// One declaration a module answers: the export that answers it, and how each value crosses.
struct Row {
    function: Arc<ForeignFunction>,
    export: String,
    params: Vec<Crossing>,
    returns: Returns,
}

/// What a refusal names, and what a bundle says a module is: the module, and the package whose manifest declared it.
struct Subject {
    package: String,
    name: String,
}

impl fmt::Display for Subject {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "the module `{}` of `/{}`",
            self.name, self.package
        )
    }
}

impl Subject {
    /// A refusal under `tag`, of this module.
    fn refused(&self, tag: &'static str) -> Unlinked {
        Unlinked::of(tag).about(&self.package, &self.name)
    }
}

/// A module resolved against the rows a program reaches: refused if no plugin can be made of it, and each export that answers a reached row held to that row's declaration. Nothing is instantiated here: an instance is made where a program is run ([`Plugin::instantiate`]), so one resolution serves every run of the program.
pub struct Plugin {
    subject: Subject,
    compiled: MachineCode,
    /// Whether the module exports a [`MEMORY`], which a byte string, or an answer of several results, crosses through.
    memory: bool,
    /// The conventions its allocator's name says it follows, where it exports one a byte string can reach its memory through.
    convention: Option<Convention>,
    rows: Vec<Row>,
}

impl Plugin {
    /// This module as a bundle carries it: its machine code written out by `written`, beside the answers it was held to.
    pub fn bundled(&self, written: &impl Fn(&MachineCode) -> Vec<u8>) -> BundledPlugin {
        BundledPlugin {
            package: self.subject.package.clone(),
            name: self.subject.name.clone(),
            answers: self
                .rows
                .iter()
                .map(|row| (row.function.name().to_string(), row.export.clone()))
                .collect(),
            payload: written(&self.compiled),
        }
    }

    /// Refuse a `module` that is not a plugin before it can become one.
    ///
    /// The checks are the whole of what "a plugin" means, each made of the module's own types and refused by name rather than left to a `LinkError` that would report one missing import and stop.
    fn of(module: &DeclaredModule) -> Result<Self, Unlinked> {
        let subject = Subject {
            package: module.package.clone(),
            name: module.name.clone(),
        };
        let compiled = module.code.module();

        // Every import at once, rather than whichever one a linker would reach first.
        let demanded = compiled
            .imports()
            .map(|import| format!("`{}.{}`", import.module(), import.name()))
            .collect::<Vec<_>>();
        if !demanded.is_empty() {
            return Err(subject
                .refused("surplus import")
                .stating(format_args!("{subject} imports {}", demanded.join(", ")))
                .stating("nothing is supplied to a foreign module")
                .stating(
                    "it reaches no environment, which is what lets it compute and nothing else",
                )
                .stating(
                    "build it freestanding, `wasm32-unknown-unknown` rather than a WASI target",
                ));
        }

        // What a module must export beside its rows is each row's to say, by what it crosses (`Row::of`): one answering scalars alone needs neither a memory nor an allocator.
        let memory = matches!(compiled.get_export(MEMORY), Some(ExternType::Memory(_)));
        let convention =
            if exported(compiled, REALLOC) == Some((spelled(&["i32"; 4]), spelled(&["i32"]))) {
                Some(Convention::Canonical)
            } else if exported(compiled, ALLOC) == Some((spelled(&["i32"]), spelled(&["i32"]))) {
                Some(Convention::Own)
            } else {
                None
            };

        Ok(Self {
            subject,
            compiled: module.code.clone(),
            memory,
            convention,
            rows: Vec::new(),
        })
    }

    /// The refusal of a row that needs an allocator, `why` saying what of the row needs one, where the module exports none.
    fn lacks_allocator(&self, why: fmt::Arguments<'_>) -> Unlinked {
        let subject = &self.subject;
        subject
            .refused("missing export")
            .stating(format_args!(
                "{subject} exports neither `{REALLOC}` nor an `{ALLOC}` taking a size and answering an offset"
            ))
            .stating(why)
    }

    /// The rows the module was resolved for, each as the program declares it.
    pub fn answers(&self) -> impl Iterator<Item = &Arc<ForeignFunction>> {
        self.rows.iter().map(|row| &row.function)
    }

    /// The names the module exports, for a refusal to list.
    fn exports(&self) -> Vec<String> {
        self.compiled
            .module()
            .exports()
            .map(|export| export.name().to_string())
            .collect()
    }

    /// Instantiate the module into `store`, the store of the program about to run, and answer in `answers` each row it was resolved for.
    ///
    /// An answer holds the instance's handles and enters them through the caller it is called with, which is that same store: the module's frames are counted where the program's are.
    pub fn instantiate(
        self: &Arc<Self>,
        store: &mut Store<Guest>,
        answers: &mut Answers,
    ) -> Result<(), Stop> {
        let subject = &self.subject;

        // Instantiating runs the module's start function, an entry into it like any other, on the stack the program is about to run on.
        let instance = Linker::new(store.engine())
            .instantiate(&mut *store, self.compiled.module())
            .map_err(|error| {
                Stop::of(
                    "module failure",
                    format_args!(
                        "{subject} could not be instantiated: {}",
                        error.root_cause()
                    ),
                )
            })?;

        // What `of` read off the module's types is found again on the instance: a failure here is this file's own.
        let missing =
            |what: &str| format!("{subject} lost its `{what}` between its types and its instance");
        // A module that exports no memory, or no allocator to write one through, answers rows of scalars alone, as `Row::of` held each of its rows to.
        let instantiated = match (self.memory, self.convention) {
            (true, Some(convention)) => Some(Instantiated {
                memory: instance
                    .get_memory(&mut *store, MEMORY)
                    .unwrap_or_else(|| panic!("{}", missing(MEMORY))),
                allocator: match convention {
                    Convention::Canonical => Allocator::Canonical(
                        instance
                            .get_typed_func(&mut *store, REALLOC)
                            .unwrap_or_else(|_| panic!("{}", missing(REALLOC))),
                    ),
                    Convention::Own => Allocator::Own(
                        instance
                            .get_typed_func(&mut *store, ALLOC)
                            .unwrap_or_else(|_| panic!("{}", missing(ALLOC))),
                    ),
                },
            }),
            _ => None,
        };

        for (index, row) in self.rows.iter().enumerate() {
            let entry = Entry {
                function: instance
                    .get_func(&mut *store, &row.export)
                    .unwrap_or_else(|| panic!("{}", missing(&row.export))),
                released: instance.get_func(&mut *store, &format!("cabi_post_{}", row.export)),
            };
            let plugin = Arc::clone(self);
            let instantiated = instantiated.clone();
            let linking: Linking = Arc::new(move |import| {
                let (plugin, instantiated) = (Arc::clone(&plugin), instantiated.clone());
                let (host, name) = (Arc::clone(import.host), import.row.name().to_string());
                let results = import.row.signature().returns.types();

                import.untyped(move |caller, params, replies| {
                    let (operands, lane) = laned(caller, params)?;
                    let (reply, slot) = replies.split_at_mut(replies.len() - 1);
                    let token = match came(caller, &*host, &name, lane)? {
                        None => {
                            plugin.rows[index].call(
                                &plugin.subject,
                                instantiated.as_ref(),
                                entry,
                                caller,
                                operands,
                                reply,
                            )?;

                            None
                        }
                        Some(Came::Settled(_)) => return Err(given_at_once()),
                        Some(Came::Fillers(token)) => {
                            filled(caller, &results, reply)?;

                            token
                        }
                    };
                    slot[0] = token.into();

                    Ok(())
                })
            });

            answers.record(
                row.function.name().to_string(),
                Stated::declared(&row.function),
                linking,
            );
        }

        Ok(())
    }
}

/// A row's export as an instance holds it: the function a call enters, and the post-return a module following the canonical ABI exports beside it, which releases the area the function answered in.
#[derive(Clone, Copy)]
struct Entry {
    function: Func,
    released: Option<Func>,
}

/// A module's instance in the store of the program that calls it: its memory and the allocator every byte string goes through. Both are handles into that store, so a call reaches the instance through the caller it arrives with.
#[derive(Clone)]
struct Instantiated {
    memory: Memory,
    allocator: Allocator,
}

/// A call into the module that failed, as the refusal a run reports: who failed, in what, and the cause at the root of the engine's chain. A trap's own display is its frames, so the root is the sentence that says what happened.
fn failed(subject: &Subject, what: &str, error: wasmtime::Error) -> wasmtime::Error {
    raised(
        "module failure",
        format_args!("{subject} failed in `{what}`: {}", error.root_cause()),
    )
}

impl Instantiated {
    /// Copy `bytes` into the module's memory through its allocator, answering the offset they landed at.
    fn write(
        &self,
        subject: &Subject,
        caller: &mut Caller<'_, Guest>,
        bytes: &[u8],
    ) -> wasmtime::Result<u32> {
        let length = u32::try_from(bytes.len()).map_err(|_| {
            raised(
                "value too large",
                format_args!(
                    "a byte string of {} bytes is too long to cross to {subject}",
                    bytes.len()
                ),
            )
        })?;

        // The module owns what it hands out: a call's argument is its to release, as the canonical ABI has it, so nothing is freed from this side.
        let offset = match &self.allocator {
            Allocator::Own(alloc) => alloc
                .call(&mut *caller, length)
                .map_err(|error| failed(subject, ALLOC, error))?,
            Allocator::Canonical(realloc) => realloc
                .call(&mut *caller, (0, 0, 1, length))
                .map_err(|error| failed(subject, REALLOC, error))?,
        };

        self.memory
            .write(&mut *caller, offset as usize, bytes)
            .map_err(|_| {
                raised(
                    "invalid answer",
                    format_args!(
                        "{subject} allocated {length} bytes at {offset}, past the end of its memory"
                    ),
                )
            })?;

        Ok(offset)
    }

    /// Read `length` bytes back out of the module's memory at `offset`, which its export `export` answered. The place is 64 bits wide, since a field's place in an area may pass what the module's 32 count, and what the memory does not hold is refused before a byte of it is asked for.
    fn read(
        &self,
        subject: &Subject,
        export: &str,
        caller: &mut Caller<'_, Guest>,
        offset: u64,
        length: u32,
    ) -> wasmtime::Result<Vec<u8>> {
        self.memory
            .data(&*caller)
            .get(offset as usize..)
            .and_then(|rest| rest.get(..length as usize))
            .map(<[u8]>::to_vec)
            .ok_or_else(|| {
                raised(
                    "invalid answer",
                    format_args!(
                        "{subject} answered `{export}` with {length} bytes at {offset}, past the end of its memory"
                    ),
                )
            })
    }
}

/// The memory and the allocator of `instantiated`, which a module holds wherever a row it answers crosses a byte string or several results, as `Row::of` resolved each row: a call without them is this file's own defect.
fn reached<'a>(
    instantiated: Option<&'a Instantiated>,
    subject: &Subject,
    export: &str,
) -> &'a Instantiated {
    let Some(instantiated) = instantiated else {
        panic!("{subject} answers `{export}` across a memory it was resolved without");
    };

    instantiated
}

/// What one wire type costs a plugin's signature, and how a value of it crosses.
///
/// A scalar is itself: a `Nat` or `Int` an `i64`, a `Bool` or a `Byte` an `i32`, an `Flt` an `f64`, as they cross to the host. A byte string is a `(ptr, len)` pair, which is why it costs two slots where a scalar costs one — the shape every raw-ABI toolchain already emits, rather than a convention invented here.
///
/// `Handle`, `List` and `Option` are refused. A handle is a reference of the host's, and a module, which imports nothing, has no row to hand one to; a list or an option holds elements whose marshalling nothing has asked for. Each is refused where a signature is read rather than mistranslated where it is called.
fn crossing(wire: WireType, subject: &Subject, declaration: &str) -> Result<Crossing, Unlinked> {
    match wire {
        WireType::Nat => Ok(Crossing::Nat),
        WireType::Int => Ok(Crossing::Int),
        WireType::Bool => Ok(Crossing::Bool),
        WireType::Byte => Ok(Crossing::Byte),
        WireType::Flt => Ok(Crossing::Float),
        WireType::Bytes => Ok(Crossing::Bytes),
        WireType::Handle | WireType::List(_) | WireType::Option(_) => Err(subject
            .refused("unsupported signature")
            .stating(format_args!(
                "{subject} answers `{declaration}`, whose signature names a `Handle`, a `List` or an `Option`"
            ))
            .stating("a foreign module takes scalars and byte strings")
            .stating("a handle is the host's own reference, and a module imports no row to hand one to")
            .stating("a list or an option has no element marshalling yet")),
    }
}

/// How one value crosses between the guest and a plugin's linear memory.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Crossing {
    Nat,
    Int,
    Bool,
    Byte,
    Float,
    Bytes,
}

impl Crossing {
    /// The core types a value of this crossing takes in a module's signature, as [`crossing`] states them.
    fn slots(self) -> &'static [&'static str] {
        match self {
            Crossing::Nat | Crossing::Int => &["i64"],
            Crossing::Bool | Crossing::Byte => &["i32"],
            Crossing::Float => &["f64"],
            Crossing::Bytes => &["i32", "i32"],
        }
    }

    /// The size and the alignment a value of this crossing has in a module's memory, as the canonical ABI lays a field out: a byte string is its offset and its length, four bytes each.
    fn layout(self) -> (u32, u32) {
        match self {
            Crossing::Nat | Crossing::Int | Crossing::Float => (8, 8),
            Crossing::Bool | Crossing::Byte => (1, 1),
            Crossing::Bytes => (8, 4),
        }
    }
}

/// How a module's export returns what it answers.
#[derive(Clone, PartialEq, Eq)]
enum Returns {
    Nothing,
    /// One scalar, as itself.
    Scalar(Crossing),
    /// A byte string as the `(ptr, len)` pair of a multi-value return: what a module with an [`ALLOC`] of its own answers.
    Pair,
    /// Whatever else a module that follows the canonical ABI answers — a byte string, or several results — as one pointer to an area holding each field in order.
    Area(Vec<Crossing>),
}

impl Returns {
    /// The core types the export's results have.
    fn slots(&self) -> &'static [&'static str] {
        match self {
            Returns::Nothing => &[],
            Returns::Scalar(crossing) => crossing.slots(),
            Returns::Pair => &["i32", "i32"],
            Returns::Area(_) => &["i32"],
        }
    }
}

/// `value` as the `Val` an untyped call answers it with.
fn written<T: Single>(caller: &mut Caller<'_, Guest>, value: T) -> wasmtime::Result<Val> {
    crossed_as(caller, value).map(Into::into)
}

/// The scalar a module answered as `value`, as it crosses to the guest: a word its type does not admit is refused.
fn lower_scalar(
    crossing: Crossing,
    value: Val,
    caller: &mut Caller<'_, Guest>,
    subject: &Subject,
    export: &str,
) -> wasmtime::Result<Val> {
    match crossing {
        Crossing::Nat => written(caller, value.unwrap_i64().cast_unsigned()),
        Crossing::Int => written(caller, value.unwrap_i64()),
        // A module's `Bool` is a word of its own choosing, so anything but `0` or `1` is refused rather than read as true.
        Crossing::Bool => match value.unwrap_i32() {
            0 => written(caller, false),
            1 => written(caller, true),
            word => Err(raised(
                "invalid answer",
                format_args!("{subject} answered `{export}` with {word}, which is no `Bool`"),
            )),
        },
        // A word past 255 is refused here rather than truncated into a different byte.
        Crossing::Byte => {
            let word = value.unwrap_i32();

            let byte = u8::try_from(word).map_err(|_| {
                raised(
                    "invalid answer",
                    format_args!("{subject} answered `{export}` with {word}, which is no byte"),
                )
            })?;

            written(caller, byte)
        }
        Crossing::Float => written(caller, value.unwrap_f64()),
        Crossing::Bytes => unreachable!("a byte string is no scalar"),
    }
}

impl Row {
    /// Hold `export` of `plugin` to the declaration `function`, where the two are resolved: a module that answers another type is refused before the program runs, and not at the first call that reaches it.
    fn of(
        plugin: &Plugin,
        export: &str,
        function: &Arc<ForeignFunction>,
    ) -> Result<Self, Unlinked> {
        let subject = &plugin.subject;
        let declaration = function.name();
        let signature = function.signature();

        let params = signature
            .params
            .iter()
            .map(|wire| crossing(*wire, subject, declaration))
            .collect::<Result<Vec<_>, _>>()?;
        let takes_bytes = params.contains(&Crossing::Bytes);
        if takes_bytes && plugin.convention.is_none() {
            return Err(plugin.lacks_allocator(format_args!(
                "`{declaration}` takes a byte string, which reaches its memory through one"
            )));
        }

        // Ending the instance is the host's to do, or an embedder's: a module reaches no environment, and its own trap is a failure of the call.
        let WireReturn::Answers(results) = &signature.returns else {
            return Err(subject
                .refused("unsupported signature")
                .stating(format_args!(
                    "{subject} answers `{declaration}`, which does not return"
                ))
                .stating(
                    "a foreign module answers a value or none, and only the host ends the program",
                ));
        };

        let fields = results
            .types()
            .iter()
            .map(|wire| crossing(*wire, subject, declaration))
            .collect::<Result<Vec<_>, _>>()?;

        let returns = match (fields.as_slice(), plugin.convention) {
            ([], _) => Returns::Nothing,
            ([scalar], _) if *scalar != Crossing::Bytes => Returns::Scalar(*scalar),
            (_, None) => {
                return Err(plugin.lacks_allocator(format_args!(
                    "`{declaration}` answers a byte string or several results, whose convention its allocator's name says"
                )));
            }
            ([Crossing::Bytes], Some(Convention::Own)) => Returns::Pair,
            (fields, Some(Convention::Canonical)) => Returns::Area(fields.to_vec()),
            // Several results at once have no spelling in a multi-value return a toolchain emits, which is what the canonical ABI's area is for.
            (_, Some(Convention::Own)) => {
                return Err(subject
                    .refused("unsupported signature")
                    .stating(format_args!(
                        "{subject} answers `{declaration}`, which yields several results"
                    ))
                    .stating(format_args!(
                        "a module with an `{ALLOC}` of its own answers one result or none"
                    ))
                    .stating(format_args!(
                        "one that follows the canonical ABI, exporting `{REALLOC}`, answers several"
                    )));
            }
        };

        if (takes_bytes || !matches!(returns, Returns::Nothing | Returns::Scalar(_)))
            && !plugin.memory
        {
            return Err(subject
                .refused("missing export")
                .stating(format_args!("{subject} exports no `{MEMORY}`"))
                .stating(format_args!(
                    "`{declaration}` crosses a byte string or several results, and each crosses through it"
                )));
        }

        let found = exported(plugin.compiled.module(), export).ok_or_else(|| {
            subject.refused("invalid export").stating(format_args!(
                "{subject} exports `{export}`, which is no function"
            ))
        })?;
        let expected = (
            params
                .iter()
                .flat_map(|crossing| crossing.slots())
                .map(|slot| slot.to_string())
                .collect::<Vec<_>>(),
            spelled(returns.slots()),
        );

        if expected != found {
            return Err(subject
                .refused("signature mismatch")
                .stating(format_args!(
                    "{subject} exports `{export}` to answer `{declaration}`"
                ))
                .stating(format_args!(
                    "obtained: ({}) -> ({})",
                    found.0.join(", "),
                    found.1.join(", ")
                ))
                .stating(format_args!(
                    "expected: ({}) -> ({})",
                    expected.0.join(", "),
                    expected.1.join(", ")
                )));
        }

        Ok(Self {
            function: Arc::clone(function),
            export: export.to_string(),
            params,
            returns,
        })
    }

    /// One call of the row: the operands marshalled out of the guest and into the module's memory, `entry` entered, and what it answers marshalled back.
    fn call(
        &self,
        subject: &Subject,
        instantiated: Option<&Instantiated>,
        entry: Entry,
        caller: &mut Caller<'_, Guest>,
        given: &[Val],
        answers: &mut [Val],
    ) -> wasmtime::Result<()> {
        let Entry { function, released } = entry;
        let export = self.export.as_str();

        // Guest -> plugin. A byte string is lifted out of its GC array and written through the plugin's allocator; a scalar is read straight off its slot.
        let mut arguments = Vec::new();
        for (index, crossing) in self.params.iter().enumerate() {
            let slot = &given[index];

            match crossing {
                Crossing::Nat => {
                    arguments.push(Val::I64(made_from::<u64>(caller, slot)?.cast_signed()))
                }
                Crossing::Int => arguments.push(Val::I64(made_from::<i64>(caller, slot)?)),
                Crossing::Bool => {
                    arguments.push(Val::I32(i32::from(made_from::<bool>(caller, slot)?)))
                }
                Crossing::Byte => {
                    arguments.push(Val::I32(i32::from(made_from::<u8>(caller, slot)?)))
                }
                Crossing::Float => {
                    arguments.push(Val::F64(made_from::<f64>(caller, slot)?.to_bits()))
                }
                Crossing::Bytes => {
                    let bytes = made_from::<Box<[u8]>>(caller, slot)?;
                    let offset =
                        reached(instantiated, subject, export).write(subject, caller, &bytes)?;

                    arguments.push(Val::I32(offset as i32));
                    arguments.push(Val::I32(bytes.len() as i32));
                }
            }
        }

        let mut returned = vec![Val::I32(0); self.returns.slots().len()];

        function
            .call(&mut *caller, &arguments, &mut returned)
            .map_err(|error| failed(subject, export, error))?;

        // Plugin -> guest, by the same reading in reverse.
        match &self.returns {
            Returns::Nothing => Ok(()),
            Returns::Scalar(crossing) => {
                answers[0] = lower_scalar(*crossing, returned[0], caller, subject, export)?;

                Ok(())
            }
            Returns::Pair => {
                let offset = returned[0].unwrap_i32() as u32;
                let length = returned[1].unwrap_i32() as u32;

                let bytes = reached(instantiated, subject, export).read(
                    subject,
                    export,
                    caller,
                    u64::from(offset),
                    length,
                )?;
                answers[0] = written(caller, bytes.into_boxed_slice())?;

                Ok(())
            }
            // Each field where the canonical ABI lays it: after the ones before it, at its own alignment. The module is told once every field is read, so it may release what the area holds.
            Returns::Area(fields) => {
                let instantiated = reached(instantiated, subject, export);
                let area = returned[0].unwrap_i32() as u32;
                let mut offset = 0;

                for (index, field) in fields.iter().enumerate() {
                    let (size, alignment) = field.layout();
                    offset = u32::next_multiple_of(offset, alignment);

                    let place = u64::from(area) + u64::from(offset);
                    let held = instantiated.read(subject, export, caller, place, size)?;

                    answers[index] = match field {
                        Crossing::Bytes => {
                            let word = |at: usize| {
                                u32::from_le_bytes(held[at..at + 4].try_into().expect("four bytes"))
                            };

                            let bytes = instantiated.read(
                                subject,
                                export,
                                caller,
                                u64::from(word(0)),
                                word(4),
                            )?;

                            written(caller, bytes.into_boxed_slice())?
                        }
                        Crossing::Nat | Crossing::Int => lower_scalar(
                            *field,
                            Val::I64(i64::from_le_bytes(
                                held[..].try_into().expect("eight bytes"),
                            )),
                            caller,
                            subject,
                            export,
                        )?,
                        Crossing::Float => lower_scalar(
                            *field,
                            Val::F64(u64::from_le_bytes(
                                held[..].try_into().expect("eight bytes"),
                            )),
                            caller,
                            subject,
                            export,
                        )?,
                        Crossing::Bool | Crossing::Byte => lower_scalar(
                            *field,
                            Val::I32(i32::from(held[0])),
                            caller,
                            subject,
                            export,
                        )?,
                    };

                    offset += size;
                }

                if let Some(released) = released {
                    released
                        .call(&mut *caller, &[Val::I32(area as i32)], &mut [])
                        .map_err(|error| failed(subject, &format!("cabi_post_{export}"), error))?;
                }

                Ok(())
            }
        }
    }
}

/// Resolve the modules a program's packages declared against `foreigns`, the rows the program reaches, into the bindings a run of it instantiates them from.
///
/// **Each export is held to its row by the store rather than by the manifests.** The [`ForeignStore`] is what actually holds the rows the program imports, so a check over it cannot disagree with what the program demands — where a check over manifests would have to predict a declaration's qualified name from its source position, which is a second derivation of something the compilation already computed.
pub fn plugin_bindings(
    foreigns: &ForeignStore,
    declared: Vec<DeclaredModule>,
) -> Result<ForeignBindings, Unlinked> {
    let mut bindings = ForeignBindings::empty();

    for module in &declared {
        let mut resolved = Plugin::of(module)?;

        for (declaration, export) in &module.answers {
            // The rows handed over are the ones the program reaches, so a claim on another is a claim nothing asks about here.
            let Some(function) = foreigns.get(declaration) else {
                continue;
            };

            let exports = resolved.exports();
            if !exports.contains(export) {
                return Err(resolved
                    .subject
                    .refused("unknown export")
                    .stating(format_args!(
                        "{} is said to answer `{declaration}` by `{export}`",
                        resolved.subject
                    ))
                    .stating("it exports no such name")
                    .stating(format_args!(
                        "it exports: {}",
                        exports
                            .iter()
                            .map(|export| format!("`{export}`"))
                            .collect::<Vec<_>>()
                            .join(", ")
                    )));
            }

            let row = Row::of(&resolved, export, function)?;
            resolved.rows.push(row);
        }

        bindings.add_module(resolved);
    }

    // A declaration is claimed once within a module, which states its answers by declaration, and across a package's modules, whose manifest is refused otherwise; two modules handed over for one declaration all the same are refused where a run admits its bindings, as any row answered twice is.
    // A row no module claims is left for the link, which follows what the program imports: the host answers it there, or it is refused by name where the program reaches it. A declaration nothing reaches asks for no implementation.
    Ok(bindings)
}
