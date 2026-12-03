//! The raw form each carrier crosses in, and how a type that crosses as one value is made from it and becomes it.
//!
//! A carrier ([`Carrier`](curios_abi::Carrier)) is given its raw form once, with the one piece of code that reads it from a `Val` and the one that writes it ([`Raw`]); a `Val` of another kind is refused as a compiler fault. A type that crosses as one value ([`Single`]) names its wire type alone, by [`WireOperand`], and says how it is made from that wire type's raw form and becomes it, its checks there: the form is computed from the wire type and stated nowhere else. How one value's form stands in what a list or an option of it is carried by is stated once for each pair of carriers ([`Within`]), so `Lift` and `Lower` are one implementation each over a single value, a list and an option.

use {
    super::{Arrays, Guest, handle_of, handle_ref, raised},
    curios_abi::{
        AnyCarrier, BytesCarrier, ClosedCode, ElemsCarrier, F64Carrier, Handle, I32Carrier,
        I64Carrier, LongsCarrier, Mode, SerialFlow, SerialOp, SerialParity, StdioMode, WireOperand,
        Wired, WordsCarrier,
    },
    wasmtime::{AnyRef, ArrayRef, ArrayRefPre, Caller, Rooted, Val},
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

/// What carries `T`'s wire type.
pub type CarrierOf<T> = <<T as WireOperand>::Wire as Wired>::Carrier;

/// The array a reference carrier crosses as, refused where the value is null or no array.
fn array(
    caller: &Caller<'_, Guest>,
    value: &Val,
    what: &str,
) -> Result<Rooted<ArrayRef>, wasmtime::Error> {
    match value {
        Val::AnyRef(Some(any)) => any
            .as_array(caller)?
            .ok_or_else(|| raised("compiler fault", format_args!("a reference is no {what}"))),
        Val::AnyRef(None) => Err(raised("compiler fault", format_args!("null is no {what}"))),
        _ => Err(raised(
            "compiler fault",
            format_args!("a number is no {what}"),
        )),
    }
}

/// Every element of the array `value` is, as the engine reads each.
fn elements(
    caller: &mut Caller<'_, Guest>,
    value: &Val,
    what: &str,
) -> Result<Vec<Val>, wasmtime::Error> {
    let array = array(caller, value, what)?;
    let length = array.len(&*caller)?;

    (0..length)
        .map(|index| array.get(&mut *caller, index))
        .collect()
}

/// A fresh array of `values`, made by the guest's allocator `pre` reads off its store's.
fn allocated(
    caller: &mut Caller<'_, Guest>,
    pre: fn(&Arrays<ArrayRefPre>) -> &ArrayRefPre,
    values: &[Val],
) -> Result<Val, wasmtime::Error> {
    let arrays = caller.data().arrays();

    Ok(Val::AnyRef(Some(
        ArrayRef::new_fixed(&mut *caller, pre(&arrays), values)?.to_anyref(),
    )))
}

impl Raw for I64Carrier {
    type Form = i64;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<i64, wasmtime::Error> {
        value
            .i64()
            .ok_or_else(|| raised("compiler fault", "a value is no i64"))
    }

    fn write(_: &mut Caller<'_, Guest>, form: i64) -> Result<Val, wasmtime::Error> {
        Ok(Val::I64(form))
    }
}

impl Raw for I32Carrier {
    type Form = i32;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<i32, wasmtime::Error> {
        value
            .i32()
            .ok_or_else(|| raised("compiler fault", "a value is no i32"))
    }

    fn write(_: &mut Caller<'_, Guest>, form: i32) -> Result<Val, wasmtime::Error> {
        Ok(Val::I32(form))
    }
}

impl Raw for F64Carrier {
    type Form = f64;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<f64, wasmtime::Error> {
        value
            .f64()
            .ok_or_else(|| raised("compiler fault", "a value is no f64"))
    }

    fn write(_: &mut Caller<'_, Guest>, form: f64) -> Result<Val, wasmtime::Error> {
        Ok(Val::F64(form.to_bits()))
    }
}

/// A byte string, read and written whole: an element at a time, a byte string costs a decoded value a byte, which is what a program that shuttles bytes pays twice for each.
impl Raw for BytesCarrier {
    type Form = Box<[u8]>;

    fn read(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Box<[u8]>, wasmtime::Error> {
        let array = array(caller, value, "byte string")?;
        let mut bytes = vec![0; array.len(&*caller)? as usize];
        array.copy_to_i8_slice(&mut *caller, &mut bytes)?;

        Ok(bytes.into_boxed_slice())
    }

    fn write(caller: &mut Caller<'_, Guest>, form: Box<[u8]>) -> Result<Val, wasmtime::Error> {
        let arrays = caller.data().arrays();

        Ok(Val::AnyRef(Some(
            ArrayRef::new_from_i8_slice(&mut *caller, &arrays.bytes, &form)?.to_anyref(),
        )))
    }
}

impl Raw for LongsCarrier {
    type Form = Vec<i64>;

    fn read(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Vec<i64>, wasmtime::Error> {
        elements(caller, value, "array of i64")?
            .iter()
            .map(|element| I64Carrier::read(caller, element))
            .collect()
    }

    fn write(caller: &mut Caller<'_, Guest>, form: Vec<i64>) -> Result<Val, wasmtime::Error> {
        let values = form.into_iter().map(Val::I64).collect::<Vec<_>>();

        allocated(caller, |arrays| &arrays.longs, &values)
    }
}

impl Raw for WordsCarrier {
    type Form = Vec<i32>;

    fn read(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Vec<i32>, wasmtime::Error> {
        elements(caller, value, "array of i32")?
            .iter()
            .map(|element| I32Carrier::read(caller, element))
            .collect()
    }

    fn write(caller: &mut Caller<'_, Guest>, form: Vec<i32>) -> Result<Val, wasmtime::Error> {
        let values = form.into_iter().map(Val::I32).collect::<Vec<_>>();

        allocated(caller, |arrays| &arrays.words, &values)
    }
}

/// An array of references, each read and written as its element's carrier reads and writes it ([`Within`]).
impl Raw for ElemsCarrier {
    type Form = Vec<Val>;

    fn read(caller: &mut Caller<'_, Guest>, value: &Val) -> Result<Vec<Val>, wasmtime::Error> {
        elements(caller, value, "array of references")
    }

    fn write(caller: &mut Caller<'_, Guest>, form: Vec<Val>) -> Result<Val, wasmtime::Error> {
        allocated(caller, |arrays| &arrays.elems, &form)
    }
}

/// A reference that is there: null is what an option's `none` is, which the option reads before its carrier.
impl Raw for AnyCarrier {
    type Form = Rooted<AnyRef>;

    fn read(_: &mut Caller<'_, Guest>, value: &Val) -> Result<Rooted<AnyRef>, wasmtime::Error> {
        match value {
            Val::AnyRef(Some(any)) => Ok(*any),
            _ => Err(raised("compiler fault", "a value is no reference")),
        }
    }

    fn write(_: &mut Caller<'_, Guest>, form: Rooted<AnyRef>) -> Result<Val, wasmtime::Error> {
        Ok(Val::AnyRef(Some(form)))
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

/// A `Byte`, a word below `256`: a word past it comes from a module this compiler did not emit, and is refused rather than truncated into a different byte.
impl Single for u8 {
    fn made(_: &mut Caller<'_, Guest>, form: i32) -> Result<Self, wasmtime::Error> {
        u8::try_from(form)
            .map_err(|_| raised("compiler fault", format_args!("{form} is not a byte")))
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
        word => Err(raised(
            "compiler fault",
            format_args!("{word} is not a Bool"),
        )),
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
                        raised("compiler fault", format_args!("{code} is not {}", $what))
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

/// How the form of one value stands in what a list or an option of it is carried by, stated once for each pair of carriers: a number in its array, a reference in the array of them, and a reference as its own option.
pub trait Within<Whole: Raw>: Raw {
    fn joined(
        caller: &mut Caller<'_, Guest>,
        forms: Vec<Self::Form>,
    ) -> Result<Whole::Form, wasmtime::Error>;

    fn split(
        caller: &mut Caller<'_, Guest>,
        whole: Whole::Form,
    ) -> Result<Vec<Self::Form>, wasmtime::Error>;
}

/// A number stands in its array as itself.
macro_rules! numbers_within {
    ($($one:ty: $form:ty => $whole:ty),+ $(,)?) => {
        $(
            impl Within<$whole> for $one {
                fn joined(_: &mut Caller<'_, Guest>, forms: Vec<$form>) -> Result<Vec<$form>, wasmtime::Error> {
                    Ok(forms)
                }

                fn split(_: &mut Caller<'_, Guest>, whole: Vec<$form>) -> Result<Vec<$form>, wasmtime::Error> {
                    Ok(whole)
                }
            }
        )+
    };
}

numbers_within!(I64Carrier: i64 => LongsCarrier, I32Carrier: i32 => WordsCarrier);

/// A reference stands in the array of references as the `Val` its own carrier writes and reads.
macro_rules! references_within {
    ($($one:ty),+ $(,)?) => {
        $(
            impl Within<ElemsCarrier> for $one {
                fn joined(caller: &mut Caller<'_, Guest>, forms: Vec<Self::Form>) -> Result<Vec<Val>, wasmtime::Error> {
                    forms.into_iter().map(|form| Self::write(caller, form)).collect()
                }

                fn split(caller: &mut Caller<'_, Guest>, whole: Vec<Val>) -> Result<Vec<Self::Form>, wasmtime::Error> {
                    whole.iter().map(|value| Self::read(caller, value)).collect()
                }
            }
        )+
    };
}

references_within!(BytesCarrier, AnyCarrier);

/// An option of a reference is the reference as it stands, so what carries it holds one of itself.
macro_rules! itself_within {
    ($($one:ty),+ $(,)?) => {
        $(
            impl Within<$one> for $one {
                fn joined(_: &mut Caller<'_, Guest>, mut forms: Vec<Self::Form>) -> Result<Self::Form, wasmtime::Error> {
                    Ok(forms.remove(0))
                }

                fn split(_: &mut Caller<'_, Guest>, whole: Self::Form) -> Result<Vec<Self::Form>, wasmtime::Error> {
                    Ok(vec![whole])
                }
            }
        )+
    };
}

itself_within!(BytesCarrier, AnyCarrier);
