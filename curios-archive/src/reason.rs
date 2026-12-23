//! What an archive is refused with.

use {
    rkyv::rancor::{Source, Trace},
    std::{error::Error, fmt},
};

/// Why a value was not written, checked or restored, in the words of what refused it.
///
/// What rkyv derives adds a trace at each field on its way out of a refusal, so an error that kept them would be as deep as the value was, and be read and freed by recursion outside every [`Roomed`](crate::Roomed) field. The reason alone is kept, in every build alike, where rkyv's own error keeps none in one without debug assertions.
#[derive(Debug)]
pub struct Reason(Box<str>);

impl fmt::Display for Reason {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.0)
    }
}

impl Error for Reason {}

impl Trace for Reason {
    fn trace<R>(self, _trace: R) -> Self
    where
        R: fmt::Debug + fmt::Display + Send + Sync + 'static,
    {
        self
    }
}

impl Source for Reason {
    fn new<T: Error + Send + Sync + 'static>(source: T) -> Self {
        Self(source.to_string().into_boxed_str())
    }
}
