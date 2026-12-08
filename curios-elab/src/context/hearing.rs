//! The context's door to the hearing it was handed: the one declaration whose judgments are written, open only while an item declaring it is judged ([`Hearing`]).

use {
    crate::Context,
    curios_core::{Global, Hearing},
    std::rc::Rc,
};

impl Context<'_> {
    /// Hand this context `hearing`, open while it judges an item declaring the declaration asked.
    pub fn hear(&mut self, hearing: Option<Rc<Hearing>>) {
        self.typing.hearing = hearing;
    }

    /// Open the hearing while the item judged next declares `declared`, where one of them is the declaration asked ([`Hearing::open`]).
    pub(crate) fn open_hearing(&self, declared: &[Global]) {
        if let Some(hearing) = &self.typing.hearing {
            hearing.open(declared);
        }
    }

    /// Close the hearing: what follows the item judged is no judgment of it.
    pub(crate) fn close_hearing(&self) {
        if let Some(hearing) = &self.typing.hearing {
            hearing.close();
        }
    }

    /// The hearing a judgment is written through, while this context judges an item declaring the declaration asked, and none anywhere else: what its reduction answers ([`Reducer::hearing`](curios_core::Reducer::hearing)).
    pub(crate) fn hearing_in_force(&self) -> Option<Rc<Hearing>> {
        self.typing
            .hearing
            .as_ref()
            .filter(|hearing| hearing.is_open())
            .cloned()
    }
}
