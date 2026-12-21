//! How a program that could not go on stopped.

#[cfg(test)]
mod tests;

use {
    crate::Unlinked,
    std::{error::Error, fmt, panic::Location},
};

/// A program's stop, as whoever ran it says it on one line: the tag a reader knows the kind of stop by, and what there is to say of this one.
///
/// **One line, and no frame of the machine.** A stop is the program's own, said alike by the compiler's `run`, by a test and by a built executable with no compiler beside it. What was running when it stopped is machine code, whose frames name nothing the program wrote.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Stop {
    pub tag: &'static str,
    pub said: String,
}

impl Stop {
    /// A stop of the kind `tag` names, of which `said` is said.
    pub fn of(tag: &'static str, said: impl fmt::Display) -> Self {
        Self {
            tag,
            said: said.to_string(),
        }
    }

    /// The refusal of a run where the program and the runtime disagree, as no program the compiler writes and the runtime that runs it do: a defect of Curios's own, which the runtime cannot lay at either side, under `runtime refusal`, saying whose it is and where it is reported. A refusal and no panic, since the run ends here and whoever hosts it goes on.
    pub fn defect(said: impl fmt::Display) -> Self {
        Self::of("runtime refusal", format_args!("{said}; {DEFECT}"))
    }
}

impl fmt::Display for Stop {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.said.is_empty() {
            true => formatter.write_str(self.tag),
            false => write!(formatter, "{}: {}", self.tag, self.said),
        }
    }
}

impl From<Unlinked> for Stop {
    /// What could not be linked where a run begins stops the run before its first step, under the refusal's own tag.
    fn from(unlinked: Unlinked) -> Self {
        Self {
            tag: unlinked.tag,
            said: unlinked.facts.join("; "),
        }
    }
}

/// A stop a host operation raises while the program runs, carried out of the wasm call as a trap and read back where the run ends.
#[derive(Debug)]
pub struct Raised(pub Stop);

impl fmt::Display for Raised {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(formatter)
    }
}

impl Error for Raised {}

/// The trap that stops the run as the kind `tag` names, saying `said`.
pub fn raised(tag: &'static str, said: impl fmt::Display) -> wasmtime::Error {
    wasmtime::Error::from(Raised(Stop::of(tag, said)))
}

/// The trap that stops the run as [`Stop::defect`] says.
pub fn raised_defect(said: impl fmt::Display) -> wasmtime::Error {
    wasmtime::Error::from(Raised(Stop::defect(said)))
}

/// Where a defect of Curios's own is reported: the issues of the repository this crate's manifest takes from the workspace's.
macro_rules! issues {
    () => {
        concat!(env!("CARGO_PKG_REPOSITORY"), "/issues")
    };
}

/// What closes a stop only a defect of Curios's own brings about: whose it is, and where it is reported. The runtime's own words, since a stop is said on its one line, the launcher takes nothing of the compiler's to say it, and the runtime cannot tell the program the compiler wrote from itself as the side at fault.
pub const DEFECT: &str = concat!("a bug in Curios: report it at ", issues!());

/// The one line a panic of the runtime's is said on where no compiler stands beside it, in the executable `compile` writes: under `compiler fault`, a panic's tag alone, what the panic said, or that it said nothing, where it stopped, where that is known, and where it is reported. The runtime's own words, as the line closing a defect's refusal is, `DEFECT`.
pub fn fault_line(said: Option<&str>, at: Option<&Location<'_>>) -> String {
    let mut line = String::from("compiler fault: the runtime stopped on a defect of its own");
    if let Some(at) = at {
        line.push_str(&format!(" at {at}"));
    }
    match said {
        Some(said) => line.push_str(&format!(": {said}")),
        None => line.push_str(", and its panic carried no message"),
    }
    line.push_str(concat!("; report it at ", issues!()));

    line
}
