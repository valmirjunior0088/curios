//! What one judgment read of other items — the certifier's half of the item graph, filed in each definition's record as [`Reads`].
//!
//! Like the calls, this is the certifier's *output*, collected where the walk consults its environment because that is the only place a read happens: a name's type or universe scheme, a declaration's registry entry, what a walk filed beside either, a definition's body. A verdict is read where an item is classified (`Certifier::outside`), and wherever a term is asked whether it names a loop (`Certifier::names_a_loop`), each of which notes it here ([`Certifier::read_verdict`](super::Certifier::read_verdict)). Every other path to another item goes through one of those, a memo included: every memo lives one declaration, so a remembered reduct was computed, and the bodies it unfolds were asked for, within the judgment that hits it.
//!
//! **Of other items, so not of itself.** What the item being judged reads of a name it declares — a recursive call's summary, its own family's entry — is no read: the item is judged again whenever it changes, and a record that read its own verdict would digest itself. The walk names the item where it begins ([`ReadRecorder::judging`]), as the elaborator's trace leaves out what a declaration asks of itself.
//!
//! **Behind a cell.** The accessors that read answer through `&Certifier`, because the seams they serve do: the closed machine's `ClosedHost`, the shared analyses' `Driver` and `Reducer` all borrow the certifier shared while handing back what they read. Noting a read is the one mutation such a borrow needs, and nothing reads the notes until the item they belong to has been judged.

use {
    curios_core::{Global, Reads},
    std::{cell::RefCell, collections::HashSet},
};

#[derive(Default)]
pub struct ReadRecorder {
    reads: RefCell<Reads>,
    /// The names the item being judged declares, whose reads are not noted.
    own: HashSet<Global>,
}

impl ReadRecorder {
    /// Note what is read from here on for the item declaring `own`, none for what is no item: a read of one of its own names is not noted.
    pub fn judging(&mut self, own: impl IntoIterator<Item = Global>) {
        self.own.clear();
        self.own.extend(own);
    }

    /// `name`'s type, universe scheme, registry entry or verdict was read, or what a walk filed beside them.
    pub fn signature(&self, name: &Global) {
        if self.own.contains(name) {
            return;
        }
        let mut reads = self.reads.borrow_mut();
        // Looked up before it is cloned: the same few names are read over and over within one judgment.
        if !reads.signatures.contains(name) {
            reads.signatures.insert(*name);
        }
    }

    /// `name`'s body was asked for.
    pub fn body(&self, name: &Global) {
        if self.own.contains(name) {
            return;
        }
        let mut reads = self.reads.borrow_mut();
        if !reads.bodies.contains(name) {
            reads.bodies.insert(*name);
        }
    }

    /// Everything read since the last take, leaving nothing behind for the next item.
    pub fn take(&self) -> Reads {
        self.reads.take()
    }
}
