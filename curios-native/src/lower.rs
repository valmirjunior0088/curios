use {
    super::{
        Asked, CarrierOf, Crosses, Guest, Lift, Linking, Nullable, Payload, Reference, Results,
        Returned, Single, WasmValue, Within, crossed_as, ending, given_at_once, raised, returning,
    },
    curios_abi::{
        AfterStatus, AnyCarrier, BytesCarrier, Carrier, ElemsCarrier, Encoded, F64Carrier,
        FloatsCarrier, Handle, HandleSlot, Held, I32Carrier, I64Carrier, LongsCarrier, StdioCodes,
        Termination, WireOperand, WireReply, WireType, WordsCarrier,
    },
    std::{any::Any, slice, sync::Arc},
    wasmtime::{AnyRef, AsContextMut, Caller, ExternRef, GcHeapOutOfMemory, I31, Rooted, Val},
};

/// An answer's results written as the wasm values they cross as — the outbound half of the boundary, `Lift` the inbound half — and what a binding's closure answers with ([`Reply`]).
///
/// One implementation writes a single value, one a list and one an option, each through what carries its wire type ([`Raw`](super::Raw), [`Within`]), beside those of `()`, the tuples and a payload behind a status.
pub trait Lower: Sized + 'static {
    /// The wasm values it crosses as: none, one, or a tuple of one a component.
    type Crossed: Results;

    /// The wire types this encodes, in order: what a run holds a binding's results to against its row.
    fn shape() -> Vec<WireType>;

    /// The wasm values `self` is, any array or reference made through `caller`.
    fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error>;

    /// What stands in place of them in a reply to come, which nothing reads.
    fn fillers(caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error>;
}

impl Lower for () {
    type Crossed = ();

    fn shape() -> Vec<WireType> {
        vec![]
    }

    fn lower(self, _: &mut Caller<'_, Guest>) -> Result<(), wasmtime::Error> {
        Ok(())
    }

    fn fillers(_: &mut Caller<'_, Guest>) -> Result<(), wasmtime::Error> {
        Ok(())
    }
}

/// A single value: its form made, and written as its carrier writes one.
impl<T: Single> Lower for T {
    type Crossed = <CarrierOf<T> as Crosses>::As;

    fn shape() -> Vec<WireType> {
        vec![T::WIRE]
    }

    fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        crossed_as(caller, self)
    }

    fn fillers(caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        CarrierOf::<T>::filler(caller)
    }
}

/// A handle's slot: the reference the handle is, or null where the reply carries none.
impl Lower for HandleSlot {
    type Crossed = Reference;

    fn shape() -> Vec<WireType> {
        vec![Self::WIRE]
    }

    fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Reference, wasmtime::Error> {
        self.0.map(|handle| handle_ref(caller, handle)).transpose()
    }

    fn fillers(caller: &mut Caller<'_, Guest>) -> Result<Reference, wasmtime::Error> {
        AnyCarrier::filler(caller)
    }
}

/// A status, then the payload's values.
impl<V: Lower<Crossed: Payload>> Lower for AfterStatus<V> {
    type Crossed = <V::Crossed as Payload>::AfterStatus;

    fn shape() -> Vec<WireType> {
        [vec![u64::WIRE], V::shape()].concat()
    }

    fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        let payload = self.payload.lower(caller)?;

        Ok(payload.after(crossed_as(caller, self.status)?))
    }

    fn fillers(caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        let payload = V::fillers(caller)?;

        Ok(payload.after(I64Carrier::filler(caller)?))
    }
}

/// What carries a list of `T`.
type ListOf<T> = <<T as WireOperand>::Wire as Held>::List;

/// What carries an option of `T`.
type OneOf<T> = <<T as WireOperand>::Wire as Held>::One;

/// A list: each element written as a single value is, into the one vector what carries the list is made from.
impl<T: Single<Wire: Held>> Lower for Vec<T>
where
    ListOf<T>: Crosses,
    CarrierOf<T>: Within<ListOf<T>>,
{
    type Crossed = <ListOf<T> as Crosses>::As;

    fn shape() -> Vec<WireType> {
        vec![<Vec<T> as WireOperand>::WIRE]
    }

    fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        let mut values = Vec::with_capacity(self.len());
        for value in self {
            values.push(crossed_as(caller, value)?.into());
        }

        <CarrierOf<T> as Within<ListOf<T>>>::holding(caller, &values)
    }

    fn fillers(caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        ListOf::<T>::filler(caller)
    }
}

/// An option: null for `none`, and for `some` its one value written as a single value is and held by what carries the option, with no list made of it.
impl<T: Single<Wire: Held>> Lower for Option<T>
where
    OneOf<T>: Crosses<As: Nullable>,
    CarrierOf<T>: Within<OneOf<T>>,
{
    type Crossed = <OneOf<T> as Crosses>::As;

    fn shape() -> Vec<WireType> {
        vec![<Option<T> as WireOperand>::WIRE]
    }

    fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        let Some(value) = self else {
            return Ok(Nullable::NULL);
        };
        let value = crossed_as(caller, value)?.into();

        <CarrierOf<T> as Within<OneOf<T>>>::holding(caller, slice::from_ref(&value))
    }

    fn fillers(_: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
        Ok(Nullable::NULL)
    }
}

/// The reference `handle` is: a standard stream's constant as the small number it is, and what a host opened as a reference that holds it, so the resource is let go of with the last of the program's references to it.
pub fn handle_ref(
    mut store: impl AsContextMut,
    handle: Handle,
) -> Result<Rooted<AnyRef>, wasmtime::Error> {
    let constant = match handle {
        Handle::Stdin => StdioCodes::STDIN,
        Handle::Stdout => StdioCodes::STDOUT,
        Handle::Stderr => StdioCodes::STDERR,
        Handle::Held(held) => {
            // The engine hands the value back inside its refusal of a full heap, whose type is then the value's: what an array's refusal is, which the run reads, is the same without it.
            let reference = ExternRef::new(&mut store, held).map_err(|error| {
                match error.downcast::<GcHeapOutOfMemory<Arc<dyn Any + Send + Sync>>>() {
                    Ok(full) => full.take_inner().1.into(),
                    Err(error) => error,
                }
            })?;

            return AnyRef::convert_extern(&mut store, reference);
        }
    };

    Ok(AnyRef::from_i31(&mut store, I31::wrapping_u32(constant)))
}

/// Tuples lower positionally, a component a result. Arities two through seven — past `file_stat`'s five results, the widest row, so an embedder's own record result has room.
macro_rules! lower_tuple {
    ($($name:ident $index:tt),+) => {
        impl<$($name: Lower<Crossed: WasmValue>),+> Lower for ($($name,)+) {
            type Crossed = ($($name::Crossed,)+);

            fn shape() -> Vec<WireType> {
                [$($name::shape()),+].concat()
            }

            fn lower(self, caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
                Ok(($(self.$index.lower(caller)?,)+))
            }

            fn fillers(caller: &mut Caller<'_, Guest>) -> Result<Self::Crossed, wasmtime::Error> {
                Ok(($($name::fillers(caller)?,)+))
            }
        }
    };
}

lower_tuple!(A 0, B 1);
lower_tuple!(A 0, B 1, C 2);
lower_tuple!(A 0, B 1, C 2, D 3);
lower_tuple!(A 0, B 1, C 2, D 3, E 4);
lower_tuple!(A 0, B 1, C 2, D 3, E 4, F 5);
lower_tuple!(A 0, B 1, C 2, D 3, E 4, F 5, G 6);

/// What an answer's closure comes back with: values that cross, which is every [`Lower`], or a [`Termination`], for a row that does not return.
pub trait Reply: Sized {
    /// What the answer comes back with, as its type states it: what a run holds to the row's declaration where the two are linked.
    fn returned() -> Returned;

    /// How the answer `f` is linked, which gives its reply at once.
    fn linking<Li: Lift>(f: impl Fn(Li) -> Self + Send + Sync + 'static) -> Linking;
}

impl<T: Lower> Reply for T {
    fn returned() -> Returned {
        Returned::Values(T::shape())
    }

    fn linking<Li: Lift>(f: impl Fn(Li) -> Self + Send + Sync + 'static) -> Linking {
        returning::<Li, T>(
            move |caller, operands| f(Li::lift(caller, operands)?).lower(caller).map(Asked::Now),
            |_, _| Err(given_at_once()),
        )
    }
}

impl Reply for Termination {
    fn returned() -> Returned {
        Returned::Never
    }

    fn linking<Li: Lift>(f: impl Fn(Li) -> Self + Send + Sync + 'static) -> Linking {
        ending(f)
    }
}

/// The wasm values the host's `reply` to a call of a row crosses as.
///
/// A reply's values are of its row's types, which is what makes them values of the row's wire types. The guest reads them unchecked, and nothing here holds them to more than their types: what a row promises beyond that is its host's to keep, and the hosts' own tests' to hold.
pub fn replied<R: WireReply<Values: Lower>>(
    reply: R,
    caller: &mut Caller<'_, Guest>,
) -> Result<<R::Values as Lower>::Crossed, wasmtime::Error> {
    match reply.encode() {
        Encoded::Reply(values) => values.lower(caller),
        // An exit asked returns into the guest: the run keeps the code, and ends with it where the program next waits.
        Encoded::Exit(code, values) => {
            caller.data_mut().ask_exit(code);

            values.lower(caller)
        }
        // A host that could not answer a row with no failure lane refuses the call, saying why. The row is not named: it is a private declaration of the library's, which whoever runs the program never wrote, and the host's sentence says what it could not do.
        Encoded::Refused(sentence) => Err(raised("host failure", sentence)),
    }
}

/// Fill `replies` with a value of each of `results`, a reply nothing reads, for an answer whose results no type states: null for what admits it, and otherwise what its carrier fills a slot with.
pub fn filled(
    caller: &mut Caller<'_, Guest>,
    results: &[WireType],
    replies: &mut [Val],
) -> Result<(), wasmtime::Error> {
    for (result, reply) in results.iter().zip(replies.iter_mut()) {
        *reply = match result.carrier() {
            _ if result.admits_null() => Reference::NULL.into(),
            Carrier::I64 => I64Carrier::filler(caller)?.into(),
            Carrier::I32 => I32Carrier::filler(caller)?.into(),
            Carrier::F64 => F64Carrier::filler(caller)?.into(),
            Carrier::Any => AnyCarrier::filler(caller)?.into(),
            Carrier::Bytes => BytesCarrier::filler(caller)?.into(),
            Carrier::Longs => LongsCarrier::filler(caller)?.into(),
            Carrier::Words => WordsCarrier::filler(caller)?.into(),
            Carrier::Floats => FloatsCarrier::filler(caller)?.into(),
            Carrier::Elems => ElemsCarrier::filler(caller)?.into(),
        };
    }

    Ok(())
}
