//! How an answer is linked: the function an import is defined by, over the lane every row that returns carries (`curios_abi::LANE_IN`, `curios_abi::LANE_OUT`).
//!
//! **A row no array crosses is a typed function's.** `Linker::func_wrap` reads the import's type off the function's own, whose parameters and results are the wasm values the answer's types cross as ([`Operands`], [`Results`]): a value of another wasm type than the row's does not compile or does not link, nothing is read by its place, and nothing is checked again as it returns. It states an array at the abstract array type alone, to which an import that states its own does not link, so a row an array crosses is defined at the row's type by `Linker::func_new`, which hands each value over as a `Val`. Which of the two a row takes is read off its types where this is compiled, so each answer is compiled in one form. A module's answer, whose signature is read where it is linked, takes the untyped form whatever its row ([`Import::untyped`]).
//!
//! **What a call is to do is decided once, whoever answers it** ([`came`], [`filing`]), apart from any row's types, so no answer compiles it again.

use {
    super::{
        Crosses, ExitTrap, Guest, HOST_CALL, Lift, Lower, Reference, WasmValue, bool_of, handle_of,
        handle_ref, host_func_type, raised_defect,
    },
    curios_abi::{
        AnyCarrier, Ended, ForeignFunction, HostOps, I32Carrier, LANE_IN, Later, Namespace,
        Refusal, Settled, Termination,
    },
    curios_tracing::profile,
    std::sync::Arc,
    wasmtime::{Caller, Linker, Val, WasmRet},
};

/// An import about to be defined: the row it is, and the host that files what answers it later.
pub struct Import<'a> {
    pub linker: &'a mut Linker<Guest>,
    pub row: &'a ForeignFunction,
    pub host: &'a Arc<dyn HostOps + Send + Sync>,
}

impl Import<'_> {
    /// Define the import by a function that is handed every value as a `Val`, at the type its row states.
    pub fn untyped(
        self,
        call: impl Fn(&mut Caller<'_, Guest>, &[Val], &mut [Val]) -> wasmtime::Result<()>
        + Send
        + Sync
        + 'static,
    ) -> wasmtime::Result<()> {
        let type_ = host_func_type(self.linker.engine(), self.row);
        let name = self.row.name().to_string();

        self.linker
            .func_new(
                Namespace::Ffi.as_str(),
                self.row.name(),
                type_,
                move |mut caller, params, results| {
                    profile!(HOST_CALL, group = &name);
                    call(&mut caller, params, results)
                },
            )
            .map(drop)
    }
}

/// How an answer is linked: the definition of the import it answers.
pub type Linking = Arc<dyn Fn(Import<'_>) -> wasmtime::Result<()> + Send + Sync>;

/// What a call through the lane comes in with beside its operands: the token of the call still pending, null where it is a first one, and whether that call is cut.
pub type Lane = (Reference, i32);

/// The wasm values an answer takes, ahead of the lane where its row returns: none, one, or a tuple of one an operand.
pub trait Operands: Sized {
    /// Whether an array is among them.
    const ARRAY: bool;

    /// Define `import`, a row that returns, by a typed function.
    fn returning<R: Results>(
        import: Import<'_>,
        call: impl Fn(&mut Caller<'_, Guest>, Self, Lane) -> wasmtime::Result<R::Laned>
        + Send
        + Sync
        + 'static,
    ) -> wasmtime::Result<()>;

    /// Define `import`, a row that does not return and so carries no lane, by a typed function.
    fn ending(
        import: Import<'_>,
        call: impl Fn(&mut Caller<'_, Guest>, Self) -> wasmtime::Result<()> + Send + Sync + 'static,
    ) -> wasmtime::Result<()>;
}

/// `$made` is the operands, made of the typed function's own parameters.
macro_rules! operands {
    ([$($value:ident)*] $operands:ty: $($param:ident)* => $made:expr) => {
        impl<$($value: WasmValue),*> Operands for $operands {
            const ARRAY: bool = false $(|| $value::ARRAY)*;

            fn returning<R: Results>(
                import: Import<'_>,
                call: impl Fn(&mut Caller<'_, Guest>, Self, Lane) -> wasmtime::Result<R::Laned>
                + Send
                + Sync
                + 'static,
            ) -> wasmtime::Result<()> {
                let name = import.row.name().to_string();

                import
                    .linker
                    .func_wrap(
                        Namespace::Ffi.as_str(),
                        import.row.name(),
                        move |mut caller: Caller<'_, Guest>, $($param: $value,)* token: Reference, cut: i32| {
                            profile!(HOST_CALL, group = &name);
                            call(&mut caller, $made, (token, cut))
                        },
                    )
                    .map(drop)
            }

            fn ending(
                import: Import<'_>,
                call: impl Fn(&mut Caller<'_, Guest>, Self) -> wasmtime::Result<()> + Send + Sync + 'static,
            ) -> wasmtime::Result<()> {
                let name = import.row.name().to_string();

                import
                    .linker
                    .func_wrap(
                        Namespace::Ffi.as_str(),
                        import.row.name(),
                        move |mut caller: Caller<'_, Guest>, $($param: $value),*| {
                            profile!(HOST_CALL, group = &name);
                            call(&mut caller, $made)
                        },
                    )
                    .map(drop)
            }
        }
    };
}

operands!([] (): => ());
operands!([A] A: a => a);
operands!([A] (A,): a => (a,));
operands!([A B] (A, B): a b => (a, b));
operands!([A B C] (A, B, C): a b c => (a, b, c));
operands!([A B C D] (A, B, C, D): a b c d => (a, b, c, d));
operands!([A B C D E] (A, B, C, D, E): a b c d e => (a, b, c, d, e));
operands!([A B C D E F] (A, B, C, D, E, F): a b c d e f => (a, b, c, d, e, f));
operands!([A B C D E F G] (A, B, C, D, E, F, G): a b c d e f g => (a, b, c, d, e, f, g));

/// The wasm values an answer comes back with, ahead of the lane's token: none, one, or a tuple of one a result.
pub trait Results: Sized {
    /// Whether an array is among them.
    const ARRAY: bool;

    /// The same with the lane's token after them, which is what a typed function returns.
    type Laned: WasmRet;

    fn beside(self, token: Reference) -> Self::Laned;

    /// Write them into an untyped call's results, a slot each.
    fn write(self, results: &mut [Val]);
}

/// Results that a status can stand ahead of: a payload's, of no more fields than the widest row's has.
pub trait Payload: Results {
    type AfterStatus: Results;

    fn after(self, status: i64) -> Self::AfterStatus;
}

impl Results for () {
    const ARRAY: bool = false;

    type Laned = (Reference,);

    fn beside(self, token: Reference) -> (Reference,) {
        (token,)
    }

    fn write(self, _: &mut [Val]) {}
}

impl Payload for () {
    type AfterStatus = i64;

    fn after(self, status: i64) -> i64 {
        status
    }
}

impl<A: WasmValue> Results for A {
    const ARRAY: bool = A::ARRAY;

    type Laned = (A, Reference);

    fn beside(self, token: Reference) -> (A, Reference) {
        (self, token)
    }

    fn write(self, results: &mut [Val]) {
        results[0] = self.into();
    }
}

impl<A: WasmValue> Payload for A {
    type AfterStatus = (i64, A);

    fn after(self, status: i64) -> (i64, A) {
        (status, self)
    }
}

macro_rules! results {
    ($($value:ident $index:tt),+) => {
        impl<$($value: WasmValue),+> Results for ($($value,)+) {
            const ARRAY: bool = $($value::ARRAY)||+;

            type Laned = ($($value,)+ Reference);

            fn beside(self, token: Reference) -> Self::Laned {
                ($(self.$index,)+ token)
            }

            fn write(self, results: &mut [Val]) {
                $(results[$index] = self.$index.into();)+
            }
        }
    };
}

results!(A 0, B 1);
results!(A 0, B 1, C 2);
results!(A 0, B 1, C 2, D 3);
results!(A 0, B 1, C 2, D 3, E 4);
results!(A 0, B 1, C 2, D 3, E 4, F 5);
results!(A 0, B 1, C 2, D 3, E 4, F 5, G 6);

macro_rules! payload {
    ($($value:ident $index:tt),+) => {
        impl<$($value: WasmValue),+> Payload for ($($value,)+) {
            type AfterStatus = (i64, $($value,)+);

            fn after(self, status: i64) -> Self::AfterStatus {
                (status, $(self.$index,)+)
            }
        }
    };
}

payload!(A 0, B 1);
payload!(A 0, B 1, C 2);
payload!(A 0, B 1, C 2, D 3);

/// What a call that asks its answer nothing comes back with: what the answer it left pending settled with, or fillers beside a token, that of the call still pending, or null where it was cut and what it asked for has ended.
pub enum Came {
    Settled(Settled),
    Fillers(Reference),
}

/// What the call of the row declared as `name` that came in with `lane` comes back with, or `None` where it is a first call, which asks its answer.
///
/// A call that asks again with a token reads the reply back once it has come, and fillers beside the token again until then; a token that names no reply `host` holds refuses the call. A call that is cut with its token answers fillers beside it too, until what it asked for has ended, and beside none once it has, which is how it answers from then on, however it is asked; so does one cut with none.
pub fn came(
    caller: &mut Caller<'_, Guest>,
    host: &(dyn HostOps + Send + Sync),
    name: &str,
    (token, cut): Lane,
) -> wasmtime::Result<Option<Came>> {
    let pending = token
        .map(|token| handle_of(&mut *caller, Some(&token)))
        .transpose()?;

    match (pending, bool_of(cut)?) {
        (None, false) => Ok(None),
        (None, true) => Ok(Some(Came::Fillers(None))),
        (Some(pending), cut) => match host.settled(pending, cut) {
            Ok(Some(Ended::Settled(settled))) => Ok(Some(Came::Settled(settled))),
            Ok(Some(Ended::Cut)) => Ok(Some(Came::Fillers(None))),
            Ok(None) => Ok(Some(Came::Fillers(token))),
            // A call asks again only with the token its own filing answered, so a host that holds no answer under it is a defect and no failure of the machine's.
            Err(Refusal(why)) => Err(raised_defect(format_args!("{name}: {why}"))),
        },
    }
}

/// What a first call comes back with whose reply is `reply`, one that comes later: filed with `host`, what it settled with where the host found it settled at once, and fillers beside the token it is filed under otherwise, which the call suspends on.
fn filing(
    caller: &mut Caller<'_, Guest>,
    host: &(dyn HostOps + Send + Sync),
    reply: Later<Settled>,
) -> wasmtime::Result<Came> {
    match host.later(reply) {
        Ok(settled) => Ok(Came::Settled(settled)),
        Err(token) => handle_ref(caller, token).map(|token| Came::Fillers(Some(token))),
    }
}

/// What an answer comes back with where it is asked: its reply, or one that comes later for the host to file.
pub enum Asked<R> {
    Now(R),
    Later(Later<Settled>),
}

/// How the answer to a row that returns is linked, its operands read as `Li` and its reply written as `Lo`: `ask` asks it for its reply to a first call's operands, and `settle` writes the reply one that came later settled with, where a call asks again for it.
pub fn returning<Li: Lift, Lo: Lower>(
    ask: impl Fn(&mut Caller<'_, Guest>, Li::Crossed) -> wasmtime::Result<Asked<Lo::Crossed>>
    + Send
    + Sync
    + 'static,
    settle: impl Fn(&mut Caller<'_, Guest>, Settled) -> wasmtime::Result<Lo::Crossed>
    + Send
    + Sync
    + 'static,
) -> Linking {
    let answer = Arc::new((ask, settle));

    Arc::new(move |import| {
        let (answer, host) = (Arc::clone(&answer), Arc::clone(import.host));
        let name = import.row.name().to_string();

        define::<Li, Lo::Crossed>(import, move |caller, operands, lane| {
            let (ask, settle) = &*answer;
            let came = match came(caller, &*host, &name, lane)? {
                Some(came) => came,
                None => match ask(caller, operands)? {
                    Asked::Now(values) => return Ok((values, None)),
                    Asked::Later(reply) => filing(caller, &*host, reply)?,
                },
            };

            match came {
                Came::Settled(settled) => Ok((settle(caller, settled)?, None)),
                Came::Fillers(token) => Ok((Lo::fillers(caller)?, token)),
            }
        })
    })
}

/// Define `import`, a row that returns, by `call`, which comes back with the row's results and the lane's token: typed where no array crosses it, and untyped where one does.
fn define<Li: Lift, R: Results>(
    import: Import<'_>,
    call: impl Fn(&mut Caller<'_, Guest>, Li::Crossed, Lane) -> wasmtime::Result<(R, Reference)>
    + Send
    + Sync
    + 'static,
) -> wasmtime::Result<()> {
    if const { <Li::Crossed as Operands>::ARRAY || R::ARRAY } {
        import.untyped(move |caller, params, results| {
            let (operands, lane) = laned(caller, params)?;
            let operands = Li::crossed(caller, operands)?;
            let (values, token) = call(caller, operands, lane)?;
            let (answered, slot) = results.split_at_mut(results.len() - 1);
            values.write(answered);
            slot[0] = token.into();

            Ok(())
        })
    } else {
        Li::Crossed::returning::<R>(import, move |caller, operands, lane| {
            call(caller, operands, lane).map(|(values, token)| values.beside(token))
        })
    }
}

/// An untyped call's operands, and the lane they came in with.
pub fn laned<'a>(
    caller: &mut Caller<'_, Guest>,
    params: &'a [Val],
) -> wasmtime::Result<(&'a [Val], Lane)> {
    let (operands, lane) = params.split_at(params.len() - LANE_IN.len());
    let token = AnyCarrier::of(caller, &lane[0])?;
    let cut = I32Carrier::of(caller, &lane[1])?;

    Ok((operands, (token, cut)))
}

/// How the answer `f` to a row that does not return is linked: the code it ends the program with is carried out as the guest-exit trap, the one way an answer ends the instance, so what answers such a row cannot return into the guest, which holds no code for a return from it. Such a row carries no lane, so nothing answers it later.
pub fn ending<Li: Lift>(f: impl Fn(Li) -> Termination + Send + Sync + 'static) -> Linking {
    let f = Arc::new(f);

    Arc::new(move |import| {
        let f = Arc::clone(&f);
        let call = move |caller: &mut Caller<'_, Guest>, operands: Li::Crossed| {
            let Termination(code) = f(Li::lift(caller, operands)?);

            Err(wasmtime::Error::from(ExitTrap(code)))
        };

        if const { <Li::Crossed as Operands>::ARRAY } {
            import.untyped(move |caller, params, _| {
                let operands = Li::crossed(caller, params)?;

                call(caller, operands)
            })
        } else {
            Li::Crossed::ending(import, call)
        }
    })
}

/// What meets a call that asks again an answer given at once, which files nothing: no call the compiler writes does.
pub fn given_at_once() -> wasmtime::Error {
    raised_defect("the call asks again for an answer given at once")
}

/// What a filed future settled with, as the reply `R` it was filed as.
pub fn taken<R: 'static>(settled: Settled) -> wasmtime::Result<R> {
    settled
        .downcast::<R>()
        .map(|reply| *reply)
        .map_err(|_| raised_defect("the call asks again for an answer another call left"))
}
