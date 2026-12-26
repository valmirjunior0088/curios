//! The raw form each carrier crosses in, and how a type that crosses as one value is made from it and becomes it.
//!
//! A carrier one value crosses in ([`Carrier`](curios_abi::Carrier)) is given its raw form once, with the one piece of code that reads it from a `Val` and the one that writes it ([`Raw`]); a `Val` of another kind is the host's own defect, since the engine hands a host each value at the type its import or its array states, and panics; what the program chooses within that type — null or another reference where an array is read, a word its type holds no value for — refuses the run as a defect of Curios's own ([`Stop::defect`](crate::Stop::defect)). A type that crosses as one value ([`Single`]) names its wire type alone, by [`WireOperand`], and says how it is made from that wire type's raw form and becomes it, its checks there: the form is computed from the wire type and stated nowhere else. A carrier that holds other values, an array of numbers or of references, has no form of its own: how one value stands in what a list or an option of it is carried by is stated once for each pair of carriers ([`Within`]), a value at a time, so `Lift` and `Lower` are one implementation each over a single value, a list and an option, and neither builds a list a second time.

use {
    super::{Arrays, Guest, array_types, handle_of, handle_ref, raised_defect},
    curios_abi::{
        AnyCarrier, BytesCarrier, ClosedCode, ElemsCarrier, F64Carrier, Handle, I32Carrier,
        I64Carrier, LongsCarrier, Mode, SerialFlow, SerialOp, SerialParity, StdioMode, WireOperand,
        Wired, WordsCarrier,
    },
    wasmtime::{AnyRef, ArrayRef, ArrayRefPre, ArrayType, Caller, Rooted, Val},
};

#[cfg(test)]
mod tests;

/// A carrier over the engine: the raw form a value it carries crosses in, read from the `Val` that holds it and written into one.
pub trait Raw {
    type Form;

    fn read(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Self::Form, wasmtime::Error>;

    fn write(caller: &mut Caller<'_, Guest>, form: Self::Form) -> Result<Val, wasmtime::Error>;
}

/// The raw form of what carries `T`'s wire type.
pub type Form<T> = <<<T as WireOperand>::Wire as Wired>::Carrier as Raw>::Form;

/// Why a `Val` is of the kind its carrier reads: the engine hands a host each value at the type its import states, and an array's elements at the array's type, which [`array()`] holds to its carrier's.
const TYPED: &str = "the engine hands a host a value of the type its import or its array states, which is its carrier's";

/// What carries `T`'s wire type.
pub type CarrierOf<T> = <<T as WireOperand>::Wire as Wired>::Carrier;

/// The array a reference carrier crosses as, of the type `of` reads off the engine's array types, which its elements are then read at: refused where the value is null, no array, or an array of another type, which the program chose within the reference type its import states. The engine hands out unrooted what a reference is cast to and what an array holds, which rooting anything else may make stale, so each is rooted as it is read.
fn array(
    caller: &mut Caller<'_, Guest>,
    value: &Val,
    of: fn(&Arrays<ArrayType>) -> &ArrayType,
    what: &str,
) -> Result<Rooted<ArrayRef>, wasmtime::Error> {
    let array = match value {
        Val::AnyRef(Some(any)) => any
            .to_rooted(&mut *caller)?
            .as_array(&*caller)?
            .ok_or_else(|| raised_defect(format_args!("a reference is no {what}")))?
            .to_rooted(&mut *caller)?,
        Val::AnyRef(None) => return Err(raised_defect(format_args!("null is no {what}"))),
        _ => panic!("a number is no {what}: {TYPED}"),
    };

    match array.matches_ty(&*caller, of(array_types(caller.engine())))? {
        true => Ok(array),
        false => Err(raised_defect(format_args!(
            "an array of another element is no {what}"
        ))),
    }
}

/// A fresh array of `values`, made by the guest's allocator `pre` reads off its store's.
fn allocated(
    caller: &mut Caller<'_, Guest>,
    pre: fn(&Arrays<ArrayRefPre>) -> &ArrayRefPre,
    values: &[Val],
) -> Result<Val, wasmtime::Error> {
    let arrays = caller.data().arrays();

    Ok(ArrayRef::new_fixed(&mut *caller, pre(&arrays), values)?.into())
}

impl Raw for I64Carrier {
    type Form = i64;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<i64, wasmtime::Error> {
        Ok(value.i64().expect(TYPED))
    }

    fn write(_: &mut Caller<'_, Guest>, form: i64) -> Result<Val, wasmtime::Error> {
        Ok(Val::I64(form))
    }
}

impl Raw for I32Carrier {
    type Form = i32;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<i32, wasmtime::Error> {
        Ok(value.i32().expect(TYPED))
    }

    fn write(_: &mut Caller<'_, Guest>, form: i32) -> Result<Val, wasmtime::Error> {
        Ok(Val::I32(form))
    }
}

impl Raw for F64Carrier {
    type Form = f64;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<f64, wasmtime::Error> {
        Ok(value.f64().expect(TYPED))
    }

    fn write(_: &mut Caller<'_, Guest>, form: f64) -> Result<Val, wasmtime::Error> {
        Ok(Val::F64(form.to_bits()))
    }
}

/// A byte string, read and written whole: an element at a time, a byte string costs a decoded value a byte, which is what a program that shuttles bytes pays twice for each.
impl Raw for BytesCarrier {
    type Form = Box<[u8]>;

    fn read(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Box<[u8]>, wasmtime::Error> {
        let array = array(caller, value, |arrays| &arrays.bytes, "byte string")?;
        let mut bytes = vec![0; array.len(&*caller)? as usize];
        array.copy_to_i8_slice(&mut *caller, &mut bytes)?;

        Ok(bytes.into_boxed_slice())
    }

    fn write(caller: &mut Caller<'_, Guest>, form: Box<[u8]>) -> Result<Val, wasmtime::Error> {
        let arrays = caller.data().arrays();

        Ok(ArrayRef::new_from_i8_slice(&mut *caller, &arrays.bytes, &form)?.into())
    }
}

/// A reference that is there: null is what an option's `none` is, which the option reads before its carrier.
impl Raw for AnyCarrier {
    type Form = Rooted<AnyRef>;

    fn read(
        caller: &mut Caller<'_, Guest>,
        value: &Val,
    ) -> Result<Rooted<AnyRef>, wasmtime::Error> {
        match value {
            Val::AnyRef(Some(any)) => any.to_rooted(caller),
            Val::AnyRef(None) => Err(raised_defect("null is no reference")),
            _ => panic!("a number is no reference: {TYPED}"),
        }
    }

    fn write(_: &mut Caller<'_, Guest>, form: Rooted<AnyRef>) -> Result<Val, wasmtime::Error> {
        Ok(form.into())
    }
}

/// A type that crosses as one value: how it is made from the raw form its wire type's carrier has, its checks there, and how it becomes that form. It names no form, which is computed from its wire type (`Form`).
pub trait Single: WireOperand<Wire: Wired<Carrier: Raw>> + Sized {
    fn made(caller: &mut Caller<'_, Guest>, form: Form<Self>) -> Result<Self, wasmtime::Error>;

    fn form(self, caller: &mut Caller<'_, Guest>) -> Result<Form<Self>, wasmtime::Error>;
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

/// How one value stands in what a list or an option of it is carried by, stated once for each pair of carriers: a number in its array, a reference in the array of them, and a reference as its own option. The whole is read and written a value at a time, each as the `Val` the value's own carrier reads and writes, so a list crosses through the one vector that holds its values and an option through none.
pub trait Within<Whole>: Raw {
    /// The whole opened to be read: its array, or the reference it is.
    type Opened;

    /// `whole` opened, and how many values it holds.
    fn opened(
        caller: &mut Caller<'_, Guest>,
        whole: &Val,
    ) -> Result<(Self::Opened, u32), wasmtime::Error>;

    /// The value at `index` of an opened whole, as the `Val` this carrier reads.
    fn held(
        caller: &mut Caller<'_, Guest>,
        opened: &Self::Opened,
        index: u32,
    ) -> Result<Val, wasmtime::Error>;

    /// What carries `values`, each a `Val` this carrier wrote.
    fn holding(caller: &mut Caller<'_, Guest>, values: &[Val]) -> Result<Val, wasmtime::Error>;
}

/// A value stands in an array as the `Val` its own carrier reads and writes: a number in the array of its width, a reference in the array of references.
macro_rules! within_arrays {
    ($($one:ty => $whole:ty: $pre:ident, $what:literal);+ $(;)?) => {
        $(
            impl Within<$whole> for $one {
                type Opened = Rooted<ArrayRef>;

                fn opened(caller: &mut Caller<'_, Guest>, whole: &Val) -> Result<(Rooted<ArrayRef>, u32), wasmtime::Error> {
                    let array = array(caller, whole, |arrays| &arrays.$pre, $what)?;
                    let length = array.len(&*caller)?;

                    Ok((array, length))
                }

                fn held(caller: &mut Caller<'_, Guest>, opened: &Rooted<ArrayRef>, index: u32) -> Result<Val, wasmtime::Error> {
                    opened.get(caller, index)
                }

                fn holding(caller: &mut Caller<'_, Guest>, values: &[Val]) -> Result<Val, wasmtime::Error> {
                    allocated(caller, |arrays| &arrays.$pre, values)
                }
            }
        )+
    };
}

within_arrays!(
    I64Carrier => LongsCarrier: longs, "array of i64";
    I32Carrier => WordsCarrier: words, "array of i32";
    BytesCarrier => ElemsCarrier: elems, "array of references";
    AnyCarrier => ElemsCarrier: elems, "array of references";
);

/// An option of a reference is the reference as it stands, so what carries it is the one value it holds.
macro_rules! within_itself {
    ($($one:ty),+ $(,)?) => {
        $(
            impl Within<$one> for $one {
                type Opened = Val;

                fn opened(_: &mut Caller<'_, Guest>, whole: &Val) -> Result<(Val, u32), wasmtime::Error> {
                    Ok((*whole, 1))
                }

                fn held(_: &mut Caller<'_, Guest>, opened: &Val, _: u32) -> Result<Val, wasmtime::Error> {
                    Ok(*opened)
                }

                fn holding(_: &mut Caller<'_, Guest>, values: &[Val]) -> Result<Val, wasmtime::Error> {
                    match values {
                        [value] => Ok(*value),
                        values => panic!("a reference stands as one value, and its carrier wrote {}", values.len()),
                    }
                }
            }
        )+
    };
}

within_itself!(BytesCarrier, AnyCarrier);
