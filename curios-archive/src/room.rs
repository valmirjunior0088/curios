//! Room for the recursion of an archive's derived code, whose depth is its data's.
//!
//! What rkyv derives writes, checks and restores a type that reaches itself by calling itself a level of the value at a time, and every such recursion passes a field marked `#[archived_recursive]`, since a type that reaches itself does not compile here without one. [`Roomed`] is the adapter that marker stands for. The crate that owns the stack says what a level's room is ([`Room`]), as a crate that owns a type says what stands in for it ([`Proxy`](crate::Proxy)).

use {
    crate::rkyv::{
        Archive, Deserialize, Place, Portable, Serialize,
        bytecheck::CheckBytes,
        munge::munge,
        rancor::Fallible,
        with::{ArchiveWith, DeserializeWith, SerializeWith},
    },
    std::marker::PhantomData,
};

/// Room for one level of a walk whose depth is its data's.
///
/// The type implementing this is a marker: it holds nothing and is never constructed.
pub trait Room {
    /// What `walk` answers, run with room to go a level deeper.
    fn within<T>(walk: impl FnOnce() -> T) -> T;
}

/// The field adapter `#[archived_recursive]` stands for: the field is written, checked and restored within `R`, in the bytes it would have without it.
pub struct Roomed<R>(PhantomData<R>);

/// What a [`Roomed`] field is archived as: the field's own archived form, laid out as it is.
#[derive(Portable, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[rkyv(crate = crate::rkyv)]
#[repr(transparent)]
pub struct ArchivedRoomed<T, R> {
    held: T,
    room: PhantomData<R>,
}

// SAFETY: the wrapper is transparent over `T`, so it is valid exactly where the `T` it holds is, and that is what is asked.
unsafe impl<T, R, C> CheckBytes<C> for ArchivedRoomed<T, R>
where
    T: CheckBytes<C>,
    R: Room,
    C: Fallible + ?Sized,
{
    unsafe fn check_bytes(value: *const Self, context: &mut C) -> Result<(), C::Error> {
        // Written by the check itself, so a room that did not run it has no answer to give for it.
        let mut checked = None;
        // SAFETY: the wrapper is transparent over `T`, so `value` points at a `T` as it points at a wrapper, and what the caller promises of the one it promises of the other.
        R::within(|| checked = Some(unsafe { T::check_bytes(value.cast::<T>(), context) }));

        checked.expect("a room runs the walk it is handed")
    }
}

impl<F, R> ArchiveWith<F> for Roomed<R>
where
    F: Archive,
{
    type Archived = ArchivedRoomed<F::Archived, R>;
    type Resolver = F::Resolver;

    fn resolve_with(field: &F, resolver: Self::Resolver, out: Place<Self::Archived>) {
        munge!(let ArchivedRoomed { held, .. } = out);
        field.resolve(resolver, held);
    }
}

impl<F, R, S> SerializeWith<F, S> for Roomed<R>
where
    F: Serialize<S>,
    R: Room,
    S: Fallible + ?Sized,
{
    fn serialize_with(field: &F, serializer: &mut S) -> Result<Self::Resolver, S::Error> {
        R::within(|| field.serialize(serializer))
    }
}

impl<F, T, R, D> DeserializeWith<ArchivedRoomed<T, R>, F, D> for Roomed<R>
where
    T: Deserialize<F, D>,
    R: Room,
    D: Fallible + ?Sized,
{
    fn deserialize_with(field: &ArchivedRoomed<T, R>, deserializer: &mut D) -> Result<F, D::Error> {
        R::within(|| field.held.deserialize(deserializer))
    }
}
