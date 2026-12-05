use {
    super::{CarrierOf, Guest, Raw, Single, Within, raised},
    curios_abi::{Handle, Held, WireOperand, WireType},
    std::{any::Any, sync::Arc},
    wasmtime::{AnyRef, AsContextMut, Caller, ExternRef, Rooted, Val},
};

#[cfg(test)]
mod tests;

/// Decoding one host-import argument list out of wasmtime `Val`s — the inbound half of the FFI boundary (`Lower` is the outbound half). `ForeignBindings::define` and the `sys`-tier glue compose each trampoline from `Li::lift`/`Lo::lower`, so a host implementation is written against plain Rust types (`u64`, `Box<[u8]>`, [`Handle`], tuples) and never touches a `Val`.
///
/// One implementation reads a single value, one a list and one an option, each through what carries its wire type ([`Raw`], [`Within`]), beside those of `()` and the tuples. A value the guest's type does not admit — a `Bool` word past `1`, a closed code outside its table, a `Val` of another kind — is refused rather than read as something nearby: the call fails, naming what it was handed.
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

/// A single value: its carrier's raw form read, and the value made from it.
impl<T: Single> Lift for T {
    fn shape() -> Vec<WireType> {
        vec![T::WIRE]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        let form = <CarrierOf<T> as Raw>::read(caller, &params[0])?;

        T::made(caller, form)
    }
}

/// What carries a list of `T`.
type ListOf<T> = <<T as WireOperand>::Wire as Held>::List;

/// What carries an option of `T`.
type OneOf<T> = <<T as WireOperand>::Wire as Held>::One;

/// The value at `index` of an opened whole: read as its own carrier reads one, and made as a single value is.
fn held_at<T: Single, Whole>(
    caller: &mut Caller<'_, Guest>,
    opened: &<CarrierOf<T> as Within<Whole>>::Opened,
    index: u32,
) -> Result<T, wasmtime::Error>
where
    CarrierOf<T>: Within<Whole>,
{
    let value = <CarrierOf<T> as Within<Whole>>::held(caller, opened, index)?;
    let form = <CarrierOf<T> as Raw>::read(caller, &value)?;

    T::made(caller, form)
}

/// A list: what carries it opened, and each value it holds made into the one vector the list is.
impl<T: Single<Wire: Held>> Lift for Vec<T>
where
    CarrierOf<T>: Within<ListOf<T>>,
{
    fn shape() -> Vec<WireType> {
        vec![<Vec<T> as WireOperand>::WIRE]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        let (opened, count) = <CarrierOf<T> as Within<ListOf<T>>>::opened(caller, &params[0])?;
        let mut list = Vec::with_capacity(count as usize);
        for index in 0..count {
            list.push(held_at::<T, ListOf<T>>(caller, &opened, index)?);
        }

        Ok(list)
    }
}

/// An option: null for `none`, and for `some` what carries it opened and the one value it holds made. Any other count is refused, since no guest builds one.
impl<T: Single<Wire: Held>> Lift for Option<T>
where
    CarrierOf<T>: Within<OneOf<T>>,
{
    fn shape() -> Vec<WireType> {
        vec![<Option<T> as WireOperand>::WIRE]
    }

    fn lift(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self, wasmtime::Error> {
        if let Val::AnyRef(None) = params[0] {
            return Ok(None);
        }

        let (opened, count) = <CarrierOf<T> as Within<OneOf<T>>>::opened(caller, &params[0])?;

        match count {
            1 => held_at::<T, OneOf<T>>(caller, &opened, 0).map(Some),
            length => Err(raised(
                "compiler fault",
                format_args!(
                    "an option holds one value where it holds any, and this one holds {length}"
                ),
            )),
        }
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
