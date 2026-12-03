use {
    super::{CarrierOf, ExitTrap, Guest, Raw, Returned, Single, Within, raised},
    curios_abi::{
        BytesCarrier, Carrier, ElemsCarrier, Encoded, Handle, Held, HostOp, LongsCarrier,
        ReplyShape, StdioCodes, Termination, WireOperand, WireReply, WireType, WireValue,
        WordsCarrier,
    },
    std::{any::Any, slice, sync::Arc},
    wasmtime::{AnyRef, AsContextMut, Caller, ExternRef, GcHeapOutOfMemory, I31, Rooted, Val},
};

#[cfg(test)]
mod tests;

/// Encoding one host-import result list into wasmtime `Val`s — the outbound half of the FFI boundary (`Lift` is the inbound half), and what a binding's closure answers with ([`Reply`]). A host function returns plain Rust values and the trampoline lands them in wasm-typed result slots.
///
/// One implementation writes a single value, one a list and one an option, each through what carries its wire type ([`Raw`], [`Within`]), beside those of `()` and the tuples.
pub trait Lower {
    /// The wire types this encodes, in order: what a run holds a binding's results to against its row.
    fn shape() -> Vec<WireType>;

    /// Encode `self` into the import's `results` slots, allocating any GC values through `caller`. Contract: every single-value impl fills exactly `results[0]` — the alignment the tuple impls rely on to re-slice per component.
    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error>;
}

impl Lower for () {
    fn shape() -> Vec<WireType> {
        vec![]
    }

    fn lower(self, _: &mut Caller<'_, Guest>, _: &mut [Val]) -> Result<(), wasmtime::Error> {
        Ok(())
    }
}

/// A single value: its form made, and written as its carrier writes one.
impl<T: Single> Lower for T {
    fn shape() -> Vec<WireType> {
        vec![T::WIRE]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let form = self.form(caller)?;
        results[0] = <CarrierOf<T> as Raw>::write(caller, form)?;

        Ok(())
    }
}

/// What carries a list of `T`.
type ListOf<T> = <<T as WireOperand>::Wire as Held>::List;

/// What carries an option of `T`.
type OneOf<T> = <<T as WireOperand>::Wire as Held>::One;

/// A list: each element's form made, joined into what carries the list, and written.
impl<T: Single<Wire: Held<List: Raw>>> Lower for Vec<T>
where
    CarrierOf<T>: Within<ListOf<T>>,
{
    fn shape() -> Vec<WireType> {
        vec![<Vec<T> as WireOperand>::WIRE]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let forms = self
            .into_iter()
            .map(|value| value.form(caller))
            .collect::<Result<Vec<_>, _>>()?;
        let whole = <CarrierOf<T> as Within<ListOf<T>>>::joined(caller, forms)?;
        results[0] = <ListOf<T> as Raw>::write(caller, whole)?;

        Ok(())
    }
}

/// An option: null for `none`, which allocates nothing, and for `some` its one value's form joined into what carries the option, and written.
impl<T: Single<Wire: Held<One: Raw>>> Lower for Option<T>
where
    CarrierOf<T>: Within<OneOf<T>>,
{
    fn shape() -> Vec<WireType> {
        vec![<Option<T> as WireOperand>::WIRE]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let Some(value) = self else {
            results[0] = Val::AnyRef(None);

            return Ok(());
        };
        let form = value.form(caller)?;
        let whole = <CarrierOf<T> as Within<OneOf<T>>>::joined(caller, vec![form])?;
        results[0] = <OneOf<T> as Raw>::write(caller, whole)?;

        Ok(())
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

/// Tuples lower positionally: each component fills one result slot, and slicing re-aligns the single-value impls, which all write `results[0]`. Arities two through seven — past `file_stat`'s five results, the widest row, so an embedder's own record result has room.
macro_rules! lower_tuple {
    ($($name:ident $value:ident $index:tt),+) => {
        impl<$($name: Lower),+> Lower for ($($name,)+) {
            fn shape() -> Vec<WireType> {
                [$($name::shape()),+].concat()
            }

            fn lower(
                self,
                caller: &mut Caller<'_, Guest>,
                results: &mut [Val],
            ) -> Result<(), wasmtime::Error> {
                let ($($value,)+) = self;
                $($value.lower(caller, &mut results[$index..$index + 1])?;)+

                Ok(())
            }
        }
    };
}

lower_tuple!(A a 0, B b 1);
lower_tuple!(A a 0, B b 1, C c 2);
lower_tuple!(A a 0, B b 1, C c 2, D d 3);
lower_tuple!(A a 0, B b 1, C c 2, D d 3, E e 4);
lower_tuple!(A a 0, B b 1, C c 2, D d 3, E e 4, F f 5);
lower_tuple!(A a 0, B b 1, C c 2, D d 3, E e 4, F f 5, G g 6);

/// What an answer's closure comes back with: values that cross, which is every [`Lower`]; a [`Termination`], for a row that does not return; or a reply of a host's row, which is either.
pub trait Reply {
    /// What the answer comes back with, as its type states it: what a run holds to the row's declaration where the two are linked.
    fn returned() -> Returned;

    /// Carry the answer back across: its values into `results`, or the trap that ends the instance.
    fn reply(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error>;
}

impl<T: Lower> Reply for T {
    fn returned() -> Returned {
        Returned::Values(T::shape())
    }

    fn reply(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        self.lower(caller, results)
    }
}

/// A row that does not return is answered by ending the program: the code is carried out as the guest-exit trap, the one way an answer ends the instance, so what answers such a row cannot return into the guest, which holds no code for a return from it.
impl Reply for Termination {
    fn returned() -> Returned {
        Returned::Never
    }

    fn reply(self, _: &mut Caller<'_, Guest>, _: &mut [Val]) -> Result<(), wasmtime::Error> {
        Err(wasmtime::Error::from(ExitTrap(self.0)))
    }
}

/// Write one value of a reply into the slot it crosses in, as its wire type crosses.
fn written(
    value: WireValue,
    caller: &mut Caller<'_, Guest>,
    slot: &mut Val,
) -> Result<(), wasmtime::Error> {
    let slot = slice::from_mut(slot);

    match value {
        WireValue::Nat(value) => value.lower(caller, slot),
        WireValue::Int(value) => value.lower(caller, slot),
        WireValue::Bytes(bytes) => bytes.lower(caller, slot),
        WireValue::Handle(Some(handle)) => handle.lower(caller, slot),
        WireValue::Handle(None) => {
            slot[0] = Val::AnyRef(None);

            Ok(())
        }
        WireValue::BytesList(list) => list.lower(caller, slot),
    }
}

/// A host's reply to one call of the row `op`, as its binding answers it.
///
/// Lowering writes each value of the reply as its type encodes it, with no list between, which is what makes it a value of the row's wire types. The guest reads it unchecked, and nothing here holds it to more than its type: what a row promises beyond that is its host's to keep, and the hosts' own tests' to hold.
pub struct Replied<R> {
    pub op: HostOp,
    pub reply: R,
}

impl<R: WireReply> Reply for Replied<R> {
    fn returned() -> Returned {
        match R::shape() {
            ReplyShape::Never => Returned::Never,
            shape => Returned::Values(shape.types()),
        }
    }

    fn reply(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let refused = |sentence: String| {
            raised(
                "host failure",
                format_args!("{}: {sentence}", self.op.declared()),
            )
        };

        let mut slots = results.iter_mut();
        let encoded = self.reply.encode(&mut |value| {
            let slot = slots.next().ok_or_else(|| {
                raised(
                    "compiler fault",
                    format_args!(
                        "{}: a reply has more values than its type states",
                        self.op.declared()
                    ),
                )
            })?;

            written(value, caller, slot)
        })?;

        match encoded {
            Encoded::Reply => Ok(()),
            // A termination is the guest-exit trap, which unwinds the call and which `instantiate` catches for its code: the one way a host ends the instance, so no implementation of a diverging row can return into the guest.
            Encoded::Terminate(code) => Err(wasmtime::Error::from(ExitTrap(code))),
            // A host that could not answer a row with no failure lane refuses the call, naming why.
            Encoded::Refused(sentence) => Err(refused(sentence)),
        }
    }
}

/// Fill `replies` with a value of each of `results`, a reply nothing reads, read off each one's carrier: a zero for a number, null for a handle and for what admits null, and an empty array of its kind for any other reference.
pub fn filled(
    caller: &mut Caller<'_, Guest>,
    results: &[WireType],
    replies: &mut [Val],
) -> Result<(), wasmtime::Error> {
    for (result, reply) in results.iter().zip(replies.iter_mut()) {
        *reply = match result.carrier() {
            Carrier::I64 => Val::I64(0),
            Carrier::I32 => Val::I32(0),
            Carrier::F64 => Val::F64(0f64.to_bits()),
            Carrier::Any => Val::AnyRef(None),
            _ if result.admits_null() => Val::AnyRef(None),
            Carrier::Bytes => BytesCarrier::write(caller, Box::default())?,
            Carrier::Longs => LongsCarrier::write(caller, Vec::new())?,
            Carrier::Words => WordsCarrier::write(caller, Vec::new())?,
            Carrier::Elems => ElemsCarrier::write(caller, Vec::new())?,
        };
    }

    Ok(())
}
