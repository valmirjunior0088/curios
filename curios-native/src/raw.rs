//! The raw form each carrier crosses in, and how a type that crosses as one value is made from it and becomes it.
//!
//! A carrier one value crosses in ([`Carrier`](curios_abi::Carrier)) is given its raw form once, with the one piece of code that reads it from the wasm value the carrier crosses as ([`Crosses`]) and the one that writes it ([`Raw`]); a `Val` of another kind is the host's own defect, since the engine hands a host each value at the type its import or its array states, and panics; what the program chooses within that type — null or another reference where an array is read, a word its type holds no value for — refuses the run as a defect of Curios's own ([`Stop::defect`](crate::Stop::defect)). A type that crosses as one value ([`Single`]) names its wire type alone, by [`WireOperand`], and says how it is made from that wire type's raw form and becomes it, its checks there: the form is computed from the wire type and stated nowhere else. A carrier that holds other values, an array of numbers or of references, has no form of its own: how one value stands in what a list or an option of it is carried by is stated once for each pair of carriers ([`Within`]), a value at a time, so `Lift` and `Lower` are one implementation each over a single value, a list and an option, and neither builds a list a second time.

use {
    super::{Arrays, Guest, array_types, handle_of, handle_ref, raised_defect},
    curios_abi::{
        AnyCarrier, BytesCarrier, Carried, ClosedCode, ElemsCarrier, F64Carrier, FloatsCarrier,
        Handle, I32Carrier, I64Carrier, LongsCarrier, Mode, SerialFlow, SerialOp, SerialParity,
        StdioMode, WireOperand, Wired, WordsCarrier,
    },
    wasmtime::{AnyRef, ArrayRef, ArrayRefPre, Caller, GcRef, Rooted, Val, WasmTy},
};

#[cfg(test)]
mod tests;

/// A wasm value a typed function takes or answers as it stands: what one operand or one result crosses as.
pub trait WasmValue: WasmTy + Copy + Into<Val> + 'static {
    /// Whether it is an array. A typed function states one at the abstract array type, less than an import states of its own.
    const ARRAY: bool;
}

impl WasmValue for i64 {
    const ARRAY: bool = false;
}

impl WasmValue for i32 {
    const ARRAY: bool = false;
}

impl WasmValue for f64 {
    const ARRAY: bool = false;
}

/// A reference of any type, or null.
pub type Reference = Option<Rooted<AnyRef>>;

impl WasmValue for Reference {
    const ARRAY: bool = false;
}

/// An array of any element, or null.
pub type Array = Option<Rooted<ArrayRef>>;

impl WasmValue for Array {
    const ARRAY: bool = true;
}

/// A wasm value that can be null, as an option of anything crosses: null is its `none`.
pub trait Nullable: WasmValue {
    const NULL: Self;

    fn is_null(self) -> bool;
}

impl<T: GcRef> Nullable for Option<Rooted<T>>
where
    Self: WasmValue,
{
    const NULL: Self = None;

    fn is_null(self) -> bool {
        self.is_none()
    }
}

/// The one wasm value each carrier crosses as.
pub trait Crosses: Carried {
    type As: WasmValue;

    /// The value a `Val` is, where no type of ours states it: an element of an array, or an operand of an untyped function.
    fn of(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Self::As, wasmtime::Error>;

    /// What fills a slot of a reply nothing reads: a zero for a number, null for a reference of any type, and an empty array of its kind for an array.
    fn filler(caller: &mut Caller<'_, Guest>) -> Result<Self::As, wasmtime::Error>;
}

/// A number, as the wasm number it is.
macro_rules! crosses_as_numbers {
    ($($carrier:ty => $number:ty: $read:ident, $zero:literal);+ $(;)?) => {
        $(
            impl Crosses for $carrier {
                type As = $number;

                fn of(_: &mut Caller<'_, Guest>, value: &Val) -> Result<$number, wasmtime::Error> {
                    Ok(value.$read().expect(TYPED))
                }

                fn filler(_: &mut Caller<'_, Guest>) -> Result<$number, wasmtime::Error> {
                    Ok($zero)
                }
            }
        )+
    };
}

crosses_as_numbers!(
    I64Carrier => i64: i64, 0;
    I32Carrier => i32: i32, 0;
    F64Carrier => f64: f64, 0.0;
);

impl Crosses for AnyCarrier {
    type As = Reference;

    /// The engine hands out unrooted what an array holds, which rooting anything else may make stale, so it is rooted as it is read.
    fn of(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Reference, wasmtime::Error> {
        match value {
            Val::AnyRef(reference) => reference
                .map(|reference| reference.to_rooted(caller))
                .transpose(),
            _ => panic!("a number is no reference: {TYPED}"),
        }
    }

    fn filler(_: &mut Caller<'_, Guest>) -> Result<Reference, wasmtime::Error> {
        Ok(None)
    }
}

/// A carrier that is an array of one element type.
pub trait ArrayCarrier: Crosses<As = Array> {
    /// The array `value` is, of this carrier's own type, which its elements are then read at: refused where it is null, or an array of another type, which the program chose within the reference type its import states.
    fn whole(
        caller: &mut Caller<'_, Guest>,
        value: Array,
    ) -> Result<Rooted<ArrayRef>, wasmtime::Error>;

    /// What allocates one in the guest's store.
    fn allocator(arrays: &Arrays<ArrayRefPre>) -> &ArrayRefPre;
}

/// A fresh array of `values`, of `C`'s type.
fn allocated<C: ArrayCarrier>(
    caller: &mut Caller<'_, Guest>,
    values: &[Val],
) -> Result<Array, wasmtime::Error> {
    let arrays = caller.data().arrays();

    ArrayRef::new_fixed(&mut *caller, C::allocator(&arrays), values).map(Some)
}

/// Each array carrier: its array among those the engine registers, and what a refusal calls it.
macro_rules! crosses_as_arrays {
    ($($carrier:ty: $array:ident, $what:literal);+ $(;)?) => {
        $(
            impl Crosses for $carrier {
                type As = Array;

                /// A cast comes back unrooted, as an array's element does, and is rooted as one is.
                fn of(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Array, wasmtime::Error> {
                    let Some(reference) = AnyCarrier::of(caller, value)? else {
                        return Ok(None);
                    };

                    reference
                        .as_array(&*caller)?
                        .ok_or_else(|| raised_defect(concat!("a reference is no ", $what)))?
                        .to_rooted(caller)
                        .map(Some)
                }

                fn filler(caller: &mut Caller<'_, Guest>) -> Result<Array, wasmtime::Error> {
                    allocated::<Self>(caller, &[])
                }
            }

            impl ArrayCarrier for $carrier {
                fn whole(caller: &mut Caller<'_, Guest>, value: Array) -> Result<Rooted<ArrayRef>, wasmtime::Error> {
                    let array = value.ok_or_else(|| raised_defect(concat!("null is no ", $what)))?;

                    match array.matches_ty(&*caller, &array_types(caller.engine()).$array)? {
                        true => Ok(array),
                        false => Err(raised_defect(concat!("an array of another element is no ", $what))),
                    }
                }

                fn allocator(arrays: &Arrays<ArrayRefPre>) -> &ArrayRefPre {
                    &arrays.$array
                }
            }
        )+
    };
}

crosses_as_arrays!(
    BytesCarrier: bytes, "byte string";
    LongsCarrier: longs, "array of i64";
    WordsCarrier: words, "array of i32";
    FloatsCarrier: floats, "array of f64";
    ElemsCarrier: elems, "array of references";
);

/// The raw form one value crosses in through its carrier, with the one piece of code that reads it from the wasm value the carrier crosses as and the one that writes it. An array of numbers or of references has none, being read and written a value at a time ([`Within`]).
pub trait Raw: Crosses {
    type Form;

    fn read(caller: &mut Caller<'_, Guest>, value: Self::As)
    -> Result<Self::Form, wasmtime::Error>;

    fn write(caller: &mut Caller<'_, Guest>, form: Self::Form)
    -> Result<Self::As, wasmtime::Error>;
}

/// The raw form of what carries `T`'s wire type.
pub type Form<T> = <<<T as WireOperand>::Wire as Wired>::Carrier as Raw>::Form;

/// Why a `Val` is of the kind its carrier reads: the engine hands a host each value at the type its import states, and an array's elements at the array's type, which [`ArrayCarrier::whole`] holds to its carrier's.
const TYPED: &str = "the engine hands a host a value of the type its import or its array states, which is its carrier's";

/// What carries `T`'s wire type.
pub type CarrierOf<T> = <<T as WireOperand>::Wire as Wired>::Carrier;

/// A number is its own raw form.
macro_rules! raw_numbers {
    ($($carrier:ty => $number:ty),+ $(,)?) => {
        $(
            impl Raw for $carrier {
                type Form = $number;

                fn read(_: &mut Caller<'_, Guest>, value: $number) -> Result<$number, wasmtime::Error> {
                    Ok(value)
                }

                fn write(_: &mut Caller<'_, Guest>, form: $number) -> Result<$number, wasmtime::Error> {
                    Ok(form)
                }
            }
        )+
    };
}

raw_numbers!(I64Carrier => i64, I32Carrier => i32, F64Carrier => f64);

/// A byte string, read and written whole: an element at a time, a byte string costs a decoded value a byte, which is what a program that shuttles bytes pays twice for each.
impl Raw for BytesCarrier {
    type Form = Box<[u8]>;

    fn read(caller: &mut Caller<'_, Guest>, value: Array) -> Result<Box<[u8]>, wasmtime::Error> {
        let array = Self::whole(caller, value)?;
        let mut bytes = vec![0; array.len(&*caller)? as usize];
        array.copy_to_i8_slice(&mut *caller, &mut bytes)?;

        Ok(bytes.into_boxed_slice())
    }

    fn write(caller: &mut Caller<'_, Guest>, form: Box<[u8]>) -> Result<Array, wasmtime::Error> {
        let arrays = caller.data().arrays();

        ArrayRef::new_from_i8_slice(&mut *caller, Self::allocator(&arrays), &form).map(Some)
    }
}

/// A reference that is there: null is what an option's `none` is, which the option reads before its carrier.
impl Raw for AnyCarrier {
    type Form = Rooted<AnyRef>;

    fn read(
        _: &mut Caller<'_, Guest>,
        value: Reference,
    ) -> Result<Rooted<AnyRef>, wasmtime::Error> {
        value.ok_or_else(|| raised_defect("null is no reference"))
    }

    fn write(
        _: &mut Caller<'_, Guest>,
        form: Rooted<AnyRef>,
    ) -> Result<Reference, wasmtime::Error> {
        Ok(Some(form))
    }
}

/// A type that crosses as one value: how it is made from the raw form its wire type's carrier has, its checks there, and how it becomes that form. It names no form, which is computed from its wire type (`Form`).
pub trait Single: WireOperand<Wire: Wired<Carrier: Raw>> + Sized + 'static {
    fn made(caller: &mut Caller<'_, Guest>, form: Form<Self>) -> Result<Self, wasmtime::Error>;

    fn form(self, caller: &mut Caller<'_, Guest>) -> Result<Form<Self>, wasmtime::Error>;
}

/// The value of `T` that `value`, which its carrier crosses as, is.
pub fn made_of<T: Single>(
    caller: &mut Caller<'_, Guest>,
    value: <CarrierOf<T> as Crosses>::As,
) -> Result<T, wasmtime::Error> {
    let form = CarrierOf::<T>::read(caller, value)?;

    T::made(caller, form)
}

/// The value of `T` that the `Val` an untyped function is handed is.
pub fn made_from<T: Single>(
    caller: &mut Caller<'_, Guest>,
    value: &Val,
) -> Result<T, wasmtime::Error> {
    let value = CarrierOf::<T>::of(caller, value)?;

    made_of(caller, value)
}

/// What `value` crosses as.
pub fn crossed_as<T: Single>(
    caller: &mut Caller<'_, Guest>,
    value: T,
) -> Result<<CarrierOf<T> as Crosses>::As, wasmtime::Error> {
    let form = value.form(caller)?;

    CarrierOf::<T>::write(caller, form)
}

/// A `Nat`, as the `i64` its bits fill, read unsigned: every `u64` crosses whole.
impl Single for u64 {
    fn made(_: &mut Caller<'_, Guest>, form: i64) -> Result<Self, wasmtime::Error> {
        Ok(form.cast_unsigned())
    }

    fn form(self, _: &mut Caller<'_, Guest>) -> Result<i64, wasmtime::Error> {
        Ok(self.cast_signed())
    }
}

/// An `Int`, as the `i64` it is: the guest boxes one past the i31 after the call, which this side needs not know.
impl Single for i64 {
    fn made(_: &mut Caller<'_, Guest>, form: i64) -> Result<Self, wasmtime::Error> {
        Ok(form)
    }

    fn form(self, _: &mut Caller<'_, Guest>) -> Result<i64, wasmtime::Error> {
        Ok(self)
    }
}

/// A `Bool`'s word, `0` or `1` and nothing else.
impl Single for bool {
    fn made(_: &mut Caller<'_, Guest>, form: i32) -> Result<Self, wasmtime::Error> {
        bool_of(form)
    }

    fn form(self, _: &mut Caller<'_, Guest>) -> Result<i32, wasmtime::Error> {
        Ok(i32::from(self))
    }
}

/// A `Byte`, a word below `256`: a word past it is a defect of Curios's own, refused rather than truncated into a different byte.
impl Single for u8 {
    fn made(_: &mut Caller<'_, Guest>, form: i32) -> Result<Self, wasmtime::Error> {
        u8::try_from(form).map_err(|_| raised_defect(format_args!("{form} is not a byte")))
    }

    fn form(self, _: &mut Caller<'_, Guest>) -> Result<i32, wasmtime::Error> {
        Ok(i32::from(self))
    }
}

/// An `Flt`, as the binary64 it is: the guest reads it out of its box before the call and boxes the result after.
impl Single for f64 {
    fn made(_: &mut Caller<'_, Guest>, form: f64) -> Result<Self, wasmtime::Error> {
        Ok(form)
    }

    fn form(self, _: &mut Caller<'_, Guest>) -> Result<f64, wasmtime::Error> {
        Ok(self)
    }
}

impl Single for Box<[u8]> {
    fn made(_: &mut Caller<'_, Guest>, form: Box<[u8]>) -> Result<Self, wasmtime::Error> {
        Ok(form)
    }

    fn form(self, _: &mut Caller<'_, Guest>) -> Result<Box<[u8]>, wasmtime::Error> {
        Ok(self)
    }
}

/// A handle, as the reference it crosses as (`handle_of`, `handle_ref`).
impl Single for Handle {
    fn made(caller: &mut Caller<'_, Guest>, form: Rooted<AnyRef>) -> Result<Self, wasmtime::Error> {
        handle_of(caller, Some(&form))
    }

    fn form(self, caller: &mut Caller<'_, Guest>) -> Result<Rooted<AnyRef>, wasmtime::Error> {
        handle_ref(caller, self)
    }
}

/// A `Bool`'s word, `0` or `1` and nothing else.
pub fn bool_of(word: i32) -> Result<bool, wasmtime::Error> {
    match word {
        0 => Ok(false),
        1 => Ok(true),
        word => Err(raised_defect(format_args!("{word} is not a Bool"))),
    }
}

/// A closed code, as its `Nat` tag: a tag outside its table is refused, `what` naming the code in the refusal.
macro_rules! closed_codes {
    ($($code:ty: $what:literal),+ $(,)?) => {
        $(
            impl Single for $code {
                fn made(_: &mut Caller<'_, Guest>, form: i64) -> Result<Self, wasmtime::Error> {
                    let code = form.cast_unsigned();

                    <$code>::from_code(code).ok_or_else(|| {
                        raised_defect(format_args!("{code} is not {}", $what))
                    })
                }

                fn form(self, _: &mut Caller<'_, Guest>) -> Result<i64, wasmtime::Error> {
                    Ok(self.code().cast_signed())
                }
            }
        )+
    };
}

closed_codes!(
    Mode: "an open mode",
    StdioMode: "a stdio mode",
    SerialParity: "a serial parity",
    SerialFlow: "a serial flow control",
    SerialOp: "a serial control",
);

/// How one value stands in what a list or an option of it is carried by, stated once for each pair of carriers: a number in its array, a reference in the array of them, and a reference as its own option. The whole is read and written a value at a time, each as its own carrier crosses, so a list crosses through the one vector that holds its values and an option through none.
pub trait Within<Whole: Crosses>: Raw {
    /// The whole opened to be read: its array, or the reference it is.
    type Opened;

    /// `whole` opened, and how many values it holds.
    fn opened(
        caller: &mut Caller<'_, Guest>,
        whole: Whole::As,
    ) -> Result<(Self::Opened, u32), wasmtime::Error>;

    /// The value at `index` of an opened whole, as this carrier crosses.
    fn held(
        caller: &mut Caller<'_, Guest>,
        opened: &Self::Opened,
        index: u32,
    ) -> Result<Self::As, wasmtime::Error>;

    /// What carries `values`, each the `Val` of one this carrier wrote.
    fn holding(
        caller: &mut Caller<'_, Guest>,
        values: &[Val],
    ) -> Result<Whole::As, wasmtime::Error>;
}

/// A value stands in an array as the `Val` of what its own carrier crosses as: a number in the array of its width, a reference in the array of references.
macro_rules! within_arrays {
    ($($one:ty => $whole:ty),+ $(,)?) => {
        $(
            impl Within<$whole> for $one {
                type Opened = Rooted<ArrayRef>;

                fn opened(caller: &mut Caller<'_, Guest>, whole: Array) -> Result<(Rooted<ArrayRef>, u32), wasmtime::Error> {
                    let array = <$whole>::whole(caller, whole)?;
                    let length = array.len(&*caller)?;

                    Ok((array, length))
                }

                fn held(caller: &mut Caller<'_, Guest>, opened: &Rooted<ArrayRef>, index: u32) -> Result<Self::As, wasmtime::Error> {
                    let value = opened.get(&*caller, index)?;

                    Self::of(caller, &value)
                }

                fn holding(caller: &mut Caller<'_, Guest>, values: &[Val]) -> Result<Array, wasmtime::Error> {
                    allocated::<$whole>(caller, values)
                }
            }
        )+
    };
}

within_arrays!(
    I64Carrier => LongsCarrier,
    I32Carrier => WordsCarrier,
    F64Carrier => FloatsCarrier,
    BytesCarrier => ElemsCarrier,
    AnyCarrier => ElemsCarrier,
);

/// An option of a reference is the reference as it stands, so what carries it is the one value it holds.
macro_rules! within_itself {
    ($($one:ty),+ $(,)?) => {
        $(
            impl Within<$one> for $one {
                type Opened = Self::As;

                fn opened(_: &mut Caller<'_, Guest>, whole: Self::As) -> Result<(Self::As, u32), wasmtime::Error> {
                    Ok((whole, 1))
                }

                fn held(_: &mut Caller<'_, Guest>, opened: &Self::As, _: u32) -> Result<Self::As, wasmtime::Error> {
                    Ok(*opened)
                }

                fn holding(caller: &mut Caller<'_, Guest>, values: &[Val]) -> Result<Self::As, wasmtime::Error> {
                    match values {
                        [value] => Self::of(caller, value),
                        values => panic!("a reference stands as one value, and its carrier wrote {}", values.len()),
                    }
                }
            }
        )+
    };
}

within_itself!(BytesCarrier, AnyCarrier);
