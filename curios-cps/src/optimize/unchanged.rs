//! Which passes have nothing to do: each that answered that it changed nothing, with the generation of the module it was handed.

use {crate::Module, std::collections::BTreeMap};

/// The passes that last answered that they changed nothing, each by the generation of the module it was handed.
///
/// A pass's answer is a function of the module it is handed and of an allowance it alone spends, so over that module the answer is the one it gave, and the pass is not run for it. Nothing here outlives a write, which advances the generation whatever it changes.
#[derive(Debug, Default)]
pub struct Unchanged(BTreeMap<&'static str, u64>);

impl Unchanged {
    /// Whether `pass` answered that it changed nothing of `module` as it stands.
    pub fn holds(&self, pass: &'static str, module: &Module) -> bool {
        self.0.get(pass) == Some(&module.generation())
    }

    /// File that `pass` changed nothing of the module it was handed at `generation`.
    pub fn file(&mut self, pass: &'static str, generation: u64) {
        self.0.insert(pass, generation);
    }

    /// Have `pass` run again whatever it answered: what it is handed beside the module has changed.
    pub fn forget(&mut self, pass: &'static str) {
        self.0.remove(pass);
    }
}

#[cfg(test)]
mod tests;
