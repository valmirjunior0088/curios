use {
    super::ParserError,
    std::{cell::RefCell, num::NonZeroUsize},
};

/// The failures a run dropped where a parse went on past them, each recorded once: what a [`ParserState`](crate::ParserState) carries one of by its place here, so that a state stays small and `Copy`.
#[derive(Default)]
pub struct Dropped {
    failures: RefCell<Vec<ParserError>>,
}

/// Which of its run's [`Dropped`] failures a state carries: its place among them, the first being one.
#[derive(Debug, Clone, Copy)]
pub struct Carried(NonZeroUsize);

impl Carried {
    /// Its place in the list.
    fn place(self) -> usize {
        self.0.get() - 1
    }
}

impl Dropped {
    /// Records `error`, and says which it is.
    pub fn record(&self, error: ParserError) -> Carried {
        let mut failures = self.failures.borrow_mut();
        failures.push(error);

        Carried(NonZeroUsize::new(failures.len()).expect("a list just pushed to holds one"))
    }

    /// The failure `carried` names.
    pub fn failure(&self, carried: Carried) -> ParserError {
        self.failures.borrow()[carried.place()].clone()
    }

    /// Whether the failure `carried` names read further than `offset`.
    pub fn stands_past(&self, carried: Carried, offset: usize) -> bool {
        self.failures.borrow()[carried.place()].read_to() > offset
    }

    /// Whether a report tells `error` over the failure `earlier` names, which came before it.
    pub fn outranked(&self, earlier: Carried, error: &ParserError) -> bool {
        error.outranks(&self.failures.borrow()[earlier.place()])
    }

    /// Of the failures `earlier` and `later` name, the one a report tells.
    pub fn further(&self, earlier: Carried, later: Carried) -> Carried {
        match self.outranked(earlier, &self.failures.borrow()[later.place()]) {
            true => later,
            false => earlier,
        }
    }
}
