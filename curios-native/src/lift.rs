use {
    super::{Guest, raised},
    curios_abi::{
        ClosedCode, Handle, Mode, SerialFlow, SerialOp, SerialParity, StdioMode, WireLeaf, WireType,
    },
    std::{any::Any, sync::Arc},
    wasmtime::{AnyRef, AsContextMut, Caller, ExternRef, Rooted, Val},
};

#[cfg(test)]
mod tests;

/// Decoding one host-import argument list out of wasmtime `Val`s — the inbound half of the FFI boundary (`Lower` is the outbound half). `ForeignBindings::define` and the `sys`-tier glue compose each trampoline from `Li::lift`/`Lo::lower`, so a host implementation is written against plain Rust types (`u64`, `Vec<u8>`, [`Handle`], tuples) and never touches a `Val`.
///
/// A value the guest's type does not admit — a `Bool` word past `1`, a closed code outside its table — is refused rather than read as something nearby: the call fails, naming what it was handed.
pub trait Lift: Sized {
    /// The wire types this decodes, in order: what a run holds a binding's operands to against its row.
    fn shape() -> Vec<WireType>;

    /// Decode `Self` from the import's incoming `params`, reading any GC arrays through `caller`. Contract: every single-value impl consumes exactly `params[0]` — the alignment the tuple impls rely on to re-slice per component.
    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error>;
}

impl Lift for () {
    fn shape() -> Vec<WireType> {
        vec![]
    }

    fn lift(_: &mut Caller<'_, Guest>, _: &[Val]) -> Result<Self, wasmtime::Error> {
        Ok(())
    }
}

/// A handle lifts from the reference it crosses as (`handle_of`).
impl Lift for Handle {
    fn shape() -> Vec<WireType> {
        vec![WireType::Handle]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        handle_of(caller, params[0].unwrap_anyref())
    }
}

/// A closed code arrives as its `Nat` tag, and a tag outside `T`'s table is refused, `what` naming the code in the refusal.
fn lift_code<T: ClosedCode>(params: &[Val], what: &str) -> Result<T, wasmtime::Error> {
    let code = params[0].unwrap_i64().cast_unsigned();

    T::from_code(code).ok_or_else(|| raised("compiler fault", format_args!("{code} is not {what}")))
}

impl Lift for Mode {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_code(params, "an open mode")
    }
}

impl Lift for StdioMode {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_code(params, "a stdio mode")
    }
}

impl Lift for SerialParity {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_code(params, "a serial parity")
    }
}

impl Lift for SerialFlow {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_code(params, "a serial flow control")
    }
}

impl Lift for SerialOp {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_code(params, "a serial control")
    }
}

/// A `Byte` arrives as the word it is. The guest's byte is below `256`, so a word past it comes from a module this compiler did not emit, and is refused rather than truncated into a different byte.
impl Lift for u8 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Byte]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        let word = params[0].unwrap_i32();

        u8::try_from(word)
            .map_err(|_| raised("compiler fault", format_args!("{word} is not a byte")))
    }
}

/// A `Bool`'s word, `0` or `1` and nothing else.
pub fn bool_of(word: i32) -> Result<bool, wasmtime::Error> {
    match word {
        0 => Ok(false),
        1 => Ok(true),
        word => Err(raised(
            "compiler fault",
            format_args!("{word} is not a Bool"),
        )),
    }
}

/// A `Bool` arrives as its word.
impl Lift for bool {
    fn shape() -> Vec<WireType> {
        vec![WireType::Bool]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        bool_of(params[0].unwrap_i32())
    }
}

/// A `Nat` arrives as the `i64` the guest narrowed it to, read unsigned.
impl Lift for u64 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Nat]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        Ok(params[0].unwrap_i64().cast_unsigned())
    }
}

/// An `Int` arrives as the `i64` the guest narrowed it to.
impl Lift for i64 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Int]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        Ok(params[0].unwrap_i64())
    }
}

/// An `Flt` crosses as a raw binary64 in both directions, so it arrives as the number it is — the guest read it out of its box before the call, and boxes the result after.
impl Lift for f64 {
    fn shape() -> Vec<WireType> {
        vec![WireType::Flt]
    }

    fn lift(_: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        Ok(params[0].unwrap_f64())
    }
}

/// Tuples lift positionally: each component consumes one param slot, and slicing re-aligns the single-value impls, which all read `params[0]`. Arities one through seven — the one-tuple for the `sys` bindings, which lift every row's operands as a tuple whatever their count, and past the six operands of `proc_spawn` and `serial_open`, the widest rows, so an embedder's own declaration has room.
macro_rules! lift_tuple {
    ($($name:ident $index:tt),+) => {
        impl<$($name: Lift),+> Lift for ($($name,)+) {
            fn shape() -> Vec<WireType> {
                [$($name::shape()),+].concat()
            }

            fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
                Ok(($($name::lift(caller, &params[$index..$index + 1])?,)+))
            }
        }
    };
}

lift_tuple!(A 0);
lift_tuple!(A 0, B 1);
lift_tuple!(A 0, B 1, C 2);
lift_tuple!(A 0, B 1, C 2, D 3);
lift_tuple!(A 0, B 1, C 2, D 3, E 4);
lift_tuple!(A 0, B 1, C 2, D 3, E 4, F 5);
lift_tuple!(A 0, B 1, C 2, D 3, E 4, F 5, G 6);

/// Read a list of scalars: the guest's flat array, one element per slot, each already narrowed by the guest to what the wire carries — `$longs` for a `Nat` or `Int`, `$words` for a `Bool`.
fn lift_scalars(caller: &mut Caller<'_, Guest>, param: &Val) -> Result<Vec<Val>, wasmtime::Error> {
    let Val::AnyRef(Some(anyref)) = param else {
        return Err(raised("compiler fault", "expected non-null anyref"));
    };

    let array_ref = anyref
        .as_array(&*caller)?
        .ok_or_else(|| raised("compiler fault", "expected array ref"))?;

    let len = array_ref.len(&*caller)?;

    (0..len)
        .map(|index| array_ref.get(&mut *caller, index))
        .collect()
}

/// `List(Nat)`: each element read unsigned, as a `Nat` argument is.
impl Lift for Vec<u64> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Nat)]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        Ok(lift_scalars(caller, &params[0])?
            .into_iter()
            .map(|value| value.unwrap_i64().cast_unsigned())
            .collect())
    }
}

/// `List(Int)`: each element as the `Int` it is.
impl Lift for Vec<i64> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Int)]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        Ok(lift_scalars(caller, &params[0])?
            .into_iter()
            .map(|value| value.unwrap_i64())
            .collect())
    }
}

/// `List(Bool)`: each word held to `0` or `1`, as a single `Bool` is.
impl Lift for Vec<bool> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Bool)]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_scalars(caller, &params[0])?
            .into_iter()
            .map(|value| bool_of(value.unwrap_i32()))
            .collect()
    }
}

impl Lift for Box<[u8]> {
    fn shape() -> Vec<WireType> {
        vec![WireType::Bytes]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        let Val::AnyRef(Some(anyref)) = &params[0] else {
            return Err(raised("compiler fault", "expected non-null anyref"));
        };

        bytes_of(&mut *caller, anyref).map(Vec::into_boxed_slice)
    }
}

/// The bytes of the flat payload `anyref` is, as a host lifts a byte string wherever one crosses to it: a row's operand, and what an entry answers at `Bytes`.
pub fn bytes_of(
    mut store: impl AsContextMut,
    anyref: &Rooted<AnyRef>,
) -> Result<Vec<u8>, wasmtime::Error> {
    let array_ref = anyref
        .as_array(&store)?
        .ok_or_else(|| raised("compiler fault", "expected array ref"))?;

    // The whole body in one copy: read an element at a time, a byte string costs a decoded value a byte, which is what a program that shuttles bytes to a module pays twice for each.
    let mut bytes = vec![0; array_ref.len(&store)? as usize];

    array_ref.copy_to_i8_slice(&mut store, &mut bytes)?;

    Ok(bytes)
}

/// The handle `anyref` is, wherever one crosses to a host: a row's operand, or one a turn waits on. It is a standard stream's constant, or a reference a host made. Null is no handle, and neither is any other number or anything a program makes, so each is refused; whose resource a reference holds is for the host that reads it to say.
pub fn handle_of(
    mut store: impl AsContextMut,
    anyref: Option<&Rooted<AnyRef>>,
) -> Result<Handle, wasmtime::Error> {
    let refused = || raised("compiler fault", "expected a handle");
    let anyref = anyref.ok_or_else(refused)?;
    if let Some(constant) = anyref.as_i31(&store)? {
        return Handle::standard(constant.get_u32()).ok_or_else(refused);
    }

    ExternRef::convert_any(&mut store, *anyref)?
        .data(store.as_context())?
        .and_then(|data| data.downcast_ref::<Arc<dyn Any + Send + Sync>>())
        .map(|held| Handle::Held(Arc::clone(held)))
        .ok_or_else(refused)
}

/// Read a list of references, `params[0]` an array whose every element is lifted as a lone one of its type is: the inbound dual of how `lower.rs` lowers one.
fn lift_elements<T: Lift>(
    caller: &mut Caller<'_, Guest>,
    param: &Val,
) -> Result<Vec<T>, wasmtime::Error> {
    let Val::AnyRef(Some(anyref)) = param else {
        return Err(raised("compiler fault", "expected non-null anyref"));
    };

    let array_ref = anyref
        .as_array(&*caller)?
        .ok_or_else(|| raised("compiler fault", "expected array ref"))?;

    let len = array_ref.len(&*caller)?;

    (0..len)
        .map(|index| {
            let element = array_ref.get(&mut *caller, index)?;

            T::lift(caller, &[element])
        })
        .collect()
}

/// `List(Bytes)` lifts each element as the `Bytes` it is — `proc_spawn`'s argument and environment lists.
impl Lift for Vec<Box<[u8]>> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Bytes)]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_elements(caller, &params[0])
    }
}

/// `List(Handle)` lifts each element as the handle it is — `handle_ready`'s.
impl Lift for Vec<Handle> {
    fn shape() -> Vec<WireType> {
        vec![WireType::List(WireLeaf::Handle)]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        lift_elements(caller, &params[0])
    }
}

/// A value a wire list or option holds, by the leaf it crosses as, which says how an option of it crosses: as the value where that is a reference, and as its list of one where it is a scalar.
pub trait Element: Sized {
    const LEAF: WireLeaf;
}

impl Element for u64 {
    const LEAF: WireLeaf = WireLeaf::Nat;
}

impl Element for i64 {
    const LEAF: WireLeaf = WireLeaf::Int;
}

impl Element for bool {
    const LEAF: WireLeaf = WireLeaf::Bool;
}

impl Element for Box<[u8]> {
    const LEAF: WireLeaf = WireLeaf::Bytes;
}

impl Element for Handle {
    const LEAF: WireLeaf = WireLeaf::Handle;
}

/// `Option(T)`: null for `none`, and for `some` its value where that is a reference, lifted as it is alone, or the list of one its element's list would cross as where it is a scalar, lifted as that list. A list of any other length is refused, since no guest builds one.
impl<T: Element + Lift> Lift for Option<T>
where
    Vec<T>: Lift,
{
    fn shape() -> Vec<WireType> {
        vec![WireType::Option(T::LEAF)]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        if let Val::AnyRef(None) = params[0] {
            return Ok(None);
        }

        if let WireLeaf::Bytes | WireLeaf::Handle = T::LEAF {
            return T::lift(caller, params).map(Some);
        }

        let mut values = Vec::<T>::lift(caller, params)?;

        match values.len() {
            1 => Ok(values.pop()),
            length => Err(raised(
                "compiler fault",
                format_args!(
                    "an option holds one value where it holds any, and this one holds {length}"
                ),
            )),
        }
    }
}
