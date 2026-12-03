use {
    super::{Element, ExitTrap, Guest, Returned, raised},
    curios_abi::{
        Encoded, Handle, HostOp, ReplyShape, StdioCodes, Termination, WireLeaf, WireReply,
        WireType, WireValue,
    },
    std::{any::Any, slice, sync::Arc},
    wasmtime::{
        AnyRef, ArrayRef, ArrayRefPre, AsContextMut, Caller, ExternRef, GcHeapOutOfMemory, I31,
        Rooted, Val,
    },
};

#[cfg(test)]
mod tests;

/// Encoding one host-import result list into wasmtime `Val`s — the outbound half of the FFI boundary (`Lift` is the inbound half), and what a binding's closure answers with ([`Reply`]). Each impl produces the exact shape the generated code expects on that wire type (a scalar as its raw number, `Bytes` as an i8 array, `List` as an anyref-element array), so a host function returns plain Rust values and the trampoline lands them in wasm-typed result slots.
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

/// A handle lowers as the reference it is (`handle_ref`).
impl Lower for Handle {
    fn shape() -> Vec<WireType> {
        vec![WireType::Handle]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        results[0] = Val::AnyRef(Some(handle_ref(&mut *caller, self)?));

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

/// An `Int` result, as the raw `i64` it is: the guest boxes it after the call, into the i31 or past it into the boxed magnitude, neither of which this side needs to know.
impl Lower for i64 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Int]
    }

    fn lower(self, _: &mut Caller<'_, Guest>, results: &mut [Val]) -> Result<(), wasmtime::Error> {
        results[0] = Val::I64(self);

        Ok(())
    }
}

/// A `Nat` result, as the raw `i64` its bits fill: the guest reads them unsigned and boxes the number, so every `u64` crosses whole.
impl Lower for u64 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lower(self, _: &mut Caller<'_, Guest>, results: &mut [Val]) -> Result<(), wasmtime::Error> {
        results[0] = Val::I64(self.cast_signed());

        Ok(())
    }
}

/// A `Byte` result, as its word. The type holds it below 256, which is what makes the word a byte where the guest reads it unchecked.
impl Lower for u8 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Byte]
    }

    fn lower(self, _: &mut Caller<'_, Guest>, results: &mut [Val]) -> Result<(), wasmtime::Error> {
        results[0] = Val::I32(i32::from(self));

        Ok(())
    }
}

/// A `Bool` result, as its word `0` or `1`.
impl Lower for bool {
    fn shape() -> Vec<WireType> {
        vec![WireType::Bool]
    }

    fn lower(self, _: &mut Caller<'_, Guest>, results: &mut [Val]) -> Result<(), wasmtime::Error> {
        results[0] = Val::I32(i32::from(self));

        Ok(())
    }
}

/// An `Flt` result, as the raw binary64 it is: the guest wraps it in the `Flt` struct after the call, whose shape is `curios-emit`'s and nothing here should have to know.
impl Lower for f64 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Flt]
    }

    fn lower(self, _: &mut Caller<'_, Guest>, results: &mut [Val]) -> Result<(), wasmtime::Error> {
        results[0] = Val::F64(self.to_bits());

        Ok(())
    }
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

/// Lower `values` as a flat array made by `allocator`, the guest's `$longs` or `$words`.
pub fn lower_scalars(
    caller: &mut Caller<'_, Guest>,
    allocator: &ArrayRefPre,
    values: impl IntoIterator<Item = Val>,
    results: &mut [Val],
) -> Result<(), wasmtime::Error> {
    let values = values.into_iter().collect::<Vec<_>>();

    results[0] = Val::AnyRef(Some(
        ArrayRef::new_fixed(&mut *caller, allocator, &values)?.to_anyref(),
    ));

    Ok(())
}

/// `List(Nat)`: each element's bits as an `i64`, which the guest reads unsigned.
impl Lower for Vec<u64> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Nat)]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let values = self.into_iter().map(|value| Val::I64(value.cast_signed()));

        let arrays = caller.data().arrays();

        lower_scalars(caller, &arrays.longs, values, results)
    }
}

/// `List(Int)`: each element as the `i64` it is.
impl Lower for Vec<i64> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Int)]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let values = self.into_iter().map(Val::I64);

        let arrays = caller.data().arrays();

        lower_scalars(caller, &arrays.longs, values, results)
    }
}

/// `List(Bool)`: each element as the word `0` or `1`.
impl Lower for Vec<bool> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Bool)]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let values = self.into_iter().map(|value| Val::I32(i32::from(value)));

        let arrays = caller.data().arrays();

        lower_scalars(caller, &arrays.words, values, results)
    }
}

impl Lower for Box<[u8]> {
    fn shape() -> Vec<WireType> {
        vec![WireType::Bytes]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let arrays = caller.data().arrays();

        results[0] = Val::AnyRef(Some(
            ArrayRef::new_from_i8_slice(&mut *caller, &arrays.bytes, &self)?.to_anyref(),
        ));

        Ok(())
    }
}

/// `List(Bytes)`: an array of `anyref` whose elements are `Bytes` (`i8` arrays), each copied whole as a single byte string is, so a list takes the host's memory by its strings and never by their bytes. The outer element type `(mut (ref null any))` matches the codegen's `$elems`, so the array's runtime type is the one downstream `ref.cast`s expect.
impl Lower for Vec<Box<[u8]>> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Bytes)]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let arrays = caller.data().arrays();

        let elements = self
            .into_iter()
            .map(|bytes| {
                Ok(Val::AnyRef(Some(
                    ArrayRef::new_from_i8_slice(&mut *caller, &arrays.bytes, &bytes)?.to_anyref(),
                )))
            })
            .collect::<Result<Vec<_>, wasmtime::Error>>()?;

        results[0] = Val::AnyRef(Some(
            ArrayRef::new_fixed(&mut *caller, &arrays.elems, &elements)?.to_anyref(),
        ));

        Ok(())
    }
}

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

/// `List(Handle)`: each handle as the reference it is.
impl Lower for Vec<Handle> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Handle)]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        let elements = self
            .into_iter()
            .map(|handle| Ok(Val::AnyRef(Some(handle_ref(&mut *caller, handle)?))))
            .collect::<Result<Vec<_>, wasmtime::Error>>()?;
        let arrays = caller.data().arrays();

        results[0] = Val::AnyRef(Some(
            ArrayRef::new_fixed(&mut *caller, &arrays.elems, &elements)?.to_anyref(),
        ));

        Ok(())
    }
}

/// `Option(T)`: null for `none`, which allocates nothing, and for `some` its value where that is a reference, or the list of one its element's list would cross as where it is a scalar.
impl<T: Element + Lower> Lower for Option<T>
where
    Vec<T>: Lower,
{
    fn shape() -> Vec<WireType> {
        vec![WireType::Option(T::LEAF)]
    }

    fn lower(
        self,
        caller: &mut Caller<'_, Guest>,
        results: &mut [Val],
    ) -> Result<(), wasmtime::Error> {
        match (self, T::LEAF) {
            (None, _) => {
                results[0] = Val::AnyRef(None);

                Ok(())
            }
            (Some(value), WireLeaf::Bytes | WireLeaf::Handle) => value.lower(caller, results),
            (Some(value), WireLeaf::Nat | WireLeaf::Int | WireLeaf::Bool) => {
                vec![value].lower(caller, results)
            }
        }
    }
}

/// Fill `replies` with a value of each of `results`, a reply nothing reads: a zero for a scalar, an empty payload for a reference, and null for a handle or an option, whose carriers admit it.
pub fn filled(
    caller: &mut Caller<'_, Guest>,
    results: &[WireType],
    replies: &mut [Val],
) -> Result<(), wasmtime::Error> {
    for (result, reply) in results.iter().zip(replies.iter_mut()) {
        let reply = slice::from_mut(reply);

        match result {
            WireType::Nat | WireType::Int => reply[0] = Val::I64(0),
            WireType::Bool | WireType::Byte => reply[0] = Val::I32(0),
            WireType::Flt => reply[0] = Val::F64(0f64.to_bits()),
            WireType::Bytes => Box::<[u8]>::default().lower(caller, reply)?,
            WireType::Handle => reply[0] = Val::AnyRef(None),
            WireType::List(WireLeaf::Nat) => Vec::<u64>::new().lower(caller, reply)?,
            WireType::List(WireLeaf::Int) => Vec::<i64>::new().lower(caller, reply)?,
            WireType::List(WireLeaf::Bool) => Vec::<bool>::new().lower(caller, reply)?,
            WireType::List(WireLeaf::Bytes | WireLeaf::Handle) => {
                Vec::<Box<[u8]>>::new().lower(caller, reply)?
            }
            WireType::Option(_) => reply[0] = Val::AnyRef(None),
        }
    }

    Ok(())
}
