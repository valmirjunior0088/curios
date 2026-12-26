use {
    super::{
        CarrierOf, Crosses, Guest, Nullable, Operands, Single, WasmValue, Within, made_of,
        raised_defect,
    },
    curios_abi::{Handle, Held, WireOperand, WireType},
    std::{any::Any, sync::Arc},
    wasmtime::{AnyRef, AsContextMut, Caller, ExternRef, Rooted, Val},
};

#[cfg(test)]
mod tests;

/// An answer's operands read out of the wasm values they cross as — the inbound half of the boundary, `Lower` the outbound half. `ForeignBindings::define` composes an answer from the two, so a host implementation is written against plain Rust types (`u64`, `Box<[u8]>`, [`Handle`], tuples) and never touches a wasm value.
///
/// One implementation reads a single value, one a list and one an option, each through what carries its wire type ([`Raw`](super::Raw), [`Within`]), beside those of `()` and the tuples. A value the guest's type does not admit — a `Bool` word past `1`, a closed code outside its table — is refused rather than read as something nearby: the call fails, naming what it was handed.
pub trait Lift: Sized + 'static {
    /// The wasm values it crosses as: none, one, or a tuple of one a component.
    type Crossed: Operands;

    /// The wire types this decodes, in order: what a run holds a binding's operands to against its row.
    fn shape() -> Vec<WireType>;

    /// What an untyped call's `params` are of [`Crossed`](Self::Crossed), one a component.
    fn crossed(
        caller: &mut Caller<'_, Guest>,
        params: &[Val],
    ) -> Result<Self::Crossed, wasmtime::Error>;

    fn lift(
        caller: &mut Caller<'_, Guest>,
        crossed: Self::Crossed,
    ) -> Result<Self, wasmtime::Error>;
}

impl Lift for () {
    type Crossed = ();

    fn shape() -> Vec<WireType> {
        vec![]
    }

    fn crossed(_: &mut Caller<'_, Guest>, _: &[Val]) -> Result<(), wasmtime::Error> {
        Ok(())
    }

    fn lift(_: &mut Caller<'_, Guest>, (): ()) -> Result<Self, wasmtime::Error> {
        Ok(())
    }
}

/// A single value: its carrier's raw form read, and the value made from it.
impl<T: Single> Lift for T {
    type Crossed = <CarrierOf<T> as Crosses>::As;

    fn shape() -> Vec<WireType> {
        vec![T::WIRE]
    }

    fn crossed(
        caller: &mut Caller<'_, Guest>,
        params: &[Val],
    ) -> Result<Self::Crossed, wasmtime::Error> {
        CarrierOf::<T>::of(caller, &params[0])
    }

    fn lift(
        caller: &mut Caller<'_, Guest>,
        crossed: Self::Crossed,
    ) -> Result<Self, wasmtime::Error> {
        made_of(caller, crossed)
    }
}

/// What carries a list of `T`.
type ListOf<T> = <<T as WireOperand>::Wire as Held>::List;

/// What carries an option of `T`.
type OneOf<T> = <<T as WireOperand>::Wire as Held>::One;

/// The value at `index` of an opened whole, made as a single value is.
fn held_at<T: Single, Whole: Crosses>(
    caller: &mut Caller<'_, Guest>,
    opened: &<CarrierOf<T> as Within<Whole>>::Opened,
    index: u32,
) -> Result<T, wasmtime::Error>
where
    CarrierOf<T>: Within<Whole>,
{
    let value = <CarrierOf<T> as Within<Whole>>::held(caller, opened, index)?;

    made_of(caller, value)
}

/// A list: what carries it opened, and each value it holds made into the one vector the list is.
impl<T: Single<Wire: Held>> Lift for Vec<T>
where
    ListOf<T>: Crosses,
    CarrierOf<T>: Within<ListOf<T>>,
{
    type Crossed = <ListOf<T> as Crosses>::As;

    fn shape() -> Vec<WireType> {
        vec![<Vec<T> as WireOperand>::WIRE]
    }

    fn crossed(
        caller: &mut Caller<'_, Guest>,
        params: &[Val],
    ) -> Result<Self::Crossed, wasmtime::Error> {
        ListOf::<T>::of(caller, &params[0])
    }

    fn lift(
        caller: &mut Caller<'_, Guest>,
        crossed: Self::Crossed,
    ) -> Result<Self, wasmtime::Error> {
        let (opened, count) = <CarrierOf<T> as Within<ListOf<T>>>::opened(caller, crossed)?;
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
    OneOf<T>: Crosses<As: Nullable>,
    CarrierOf<T>: Within<OneOf<T>>,
{
    type Crossed = <OneOf<T> as Crosses>::As;

    fn shape() -> Vec<WireType> {
        vec![<Option<T> as WireOperand>::WIRE]
    }

    fn crossed(
        caller: &mut Caller<'_, Guest>,
        params: &[Val],
    ) -> Result<Self::Crossed, wasmtime::Error> {
        OneOf::<T>::of(caller, &params[0])
    }

    fn lift(
        caller: &mut Caller<'_, Guest>,
        crossed: Self::Crossed,
    ) -> Result<Self, wasmtime::Error> {
        if crossed.is_null() {
            return Ok(None);
        }

        let (opened, count) = <CarrierOf<T> as Within<OneOf<T>>>::opened(caller, crossed)?;

        match count {
            1 => held_at::<T, OneOf<T>>(caller, &opened, 0).map(Some),
            length => Err(raised_defect(format_args!(
                "an option holds one value where it holds any, and this one holds {length}"
            ))),
        }
    }
}

/// Tuples lift positionally, a component an operand. Arities one through seven — the one-tuple for the host's rows, which lift every row's operands as a tuple whatever their count, and past the six operands of `proc_spawn` and `serial_open`, the widest rows, so an embedder's own declaration has room.
macro_rules! lift_tuple {
    ($($name:ident $index:tt),+) => {
        impl<$($name: Lift<Crossed: WasmValue>),+> Lift for ($($name,)+) {
            type Crossed = ($($name::Crossed,)+);

            fn shape() -> Vec<WireType> {
                [$($name::shape()),+].concat()
            }

            fn crossed(caller: &mut Caller<'_, Guest>, params: &[Val]) -> Result<Self::Crossed, wasmtime::Error> {
                Ok(($($name::crossed(caller, &params[$index..$index + 1])?,)+))
            }

            fn lift(caller: &mut Caller<'_, Guest>, crossed: Self::Crossed) -> Result<Self, wasmtime::Error> {
                Ok(($($name::lift(caller, crossed.$index)?,)+))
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
    let refused = || raised_defect("expected a handle");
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
