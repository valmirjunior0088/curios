//! What the spelling suites build a spelling with: a shorten map from the globals a fixture lists, where a render reads each unit's own symbols, and the setters for the fields production fills as it builds a spelling for a scope.

use super::*;

/// [`Shorten`] for a render a reader looks at from inside `own`'s unit, over `predecessors`, the globals around it; a global listed in both is the reader's. `own` empty is a render with no reader's tier.
pub fn build_shorten(own: &[Global], predecessors: &[Global]) -> Shorten {
    let own = Symbols::of(own.iter().copied());
    let around = Symbols::of(
        predecessors
            .iter()
            .copied()
            .filter(|name| !own.contains(name)),
    );

    Shorten::over(Rc::new(own), [Rc::new(around)])
}

/// Setters only the spelling's suites call: production fills these fields as it builds a spelling for a scope.
impl Spelling {
    /// Shorten global names against the symbols of a scope (axis (b)).
    pub fn with_short_names(mut self, shorten: Rc<Shorten>) -> Self {
        self.shorten = Some(shorten);
        self
    }

    /// Mark a nominal family's implicit parameters (axis (d)), from one unit's table of them ([`Lexicon`]): a table for each call, the reader's own unit's first.
    pub fn with_nominal_plicities(mut self, plicities: Rc<Marks>) -> Self {
        self.nominal_plicities.push(plicities);
        self
    }
}
