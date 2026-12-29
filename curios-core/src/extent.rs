//! Where a term was written, as the declaration that wrote it places it.
//!
//! A term's position is an [`Extent`]: two offsets into the text of the source declaration that wrote it, its [`Anchor`], with a stamp of that text. It names no file and no line, so a declaration an edit moves lowers, elaborates and stores to what it did, and two texts of a file share every declaration the edit did not touch.
//!
//! **Where an anchor's text lies is the lowering's to say**, for the text it lowered, in `curios-surface`'s `Anchors`, which resolves an extent where a report is made: a report is the only reader a position has.
//!
//! **A declaration is anchored by its name, and one without a name by its module.** A `satisfy` declaration is anonymous, and the name it is known by is read off its signature once every item is lowered, so its terms are written under the anchor its module's unnamed declarations share and told apart by their texts' stamps: a text is found by its anchor and its stamp together.
//!
//! **A line that declares no item is a text of its module's namespace.** A `use` declaration, and the name a `mod` line gives, lower to no item, so no term holds a position in either; a report about one — a lint on an import nothing reads, or on a module nothing reaches — is placed in it all the same, as a text of the module's [`Anchored::Namespace`] anchor told apart by its stamp, sited where the report is made. A module never writes one such line twice: a repeated selector, glob or `mod` is refused.
//!
//! **An anchor is a copyable identity**, interned once per process as a path is ([`curios_common::Qualifier`]) and for its reason: every occurrence of every term a lowering builds holds one. The table is bounded by the declarations and the modules a process names.

#[cfg(test)]
mod tests;

use {
    curios_common::{Authored, Qualifier, Table, intern},
    std::{
        cell::RefCell,
        cmp::Ordering,
        collections::HashMap,
        fmt,
        hash::{Hash, Hasher},
        ptr,
        sync::{Arc, LazyLock, Mutex},
    },
};

/// What an anchor is the text of.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(key)]
pub enum Anchored {
    /// A source declaration, by the path of the first name it declares: a `def`, a group, a type with the constructors and methods it lowers to, a test.
    Declaration(Authored),
    /// The declarations a module writes under no name, its `satisfy` items, each a text of this one anchor.
    Unnamed(Qualifier),
    /// The lines a module writes that shape its namespace and declare no item — its `use` declarations, and the names its `mod` lines give — each a text of this one anchor, sited where a report stands on one.
    Namespace(Qualifier),
    /// The term a program closes with.
    Entry,
}

/// The text an [`Extent`] is measured in: one source declaration's, one of a module's unnamed ones, or the entry's.
///
/// **A reference to the one allocation of what it anchors**, so a copy is a pointer copy and equality the pointer's.
#[derive(Clone, Copy)]
#[curios_archive::archived(key)]
pub struct Anchor {
    /// Held behind a shared pointer for the archive's sake: every position of a declaration names its anchor, and a shared pointer is written once for an image however many times it is held, where what it anchors would be written at each. Archived through that pointer, so the archived comparisons agree with the live ones by construction, and read back through the process table — see [`InternedAnchor`].
    #[archived_with(InternedAnchor)]
    anchored: &'static Arc<Anchored>,
}

/// Every anchor this process has named. See `curios_common`' interner for why nothing is freed.
static ANCHORS: LazyLock<Table<Anchored, Arc<Anchored>>> =
    LazyLock::new(|| Mutex::new(HashMap::new()));

impl Anchor {
    /// The anchor of `anchored`'s text.
    pub fn of(anchored: Anchored) -> Self {
        Self {
            anchored: intern(
                &ANCHORS,
                &anchored,
                || Arc::new(anchored),
                |shared| &**shared,
            ),
        }
    }

    /// What this is the text of.
    pub fn anchored(&self) -> &'static Anchored {
        self.anchored
    }
}

/// Identity is what is anchored, and interning makes the allocation answer for it.
impl PartialEq for Anchor {
    fn eq(&self, other: &Self) -> bool {
        ptr::eq(self.anchored, other.anchored)
    }
}

impl Eq for Anchor {}

/// Ordered by what is anchored, never by the address, so a table of anchors comes out the same in every process.
impl Ord for Anchor {
    fn cmp(&self, other: &Self) -> Ordering {
        match ptr::eq(self.anchored, other.anchored) {
            true => Ordering::Equal,
            false => self.anchored.cmp(other.anchored),
        }
    }
}

impl PartialOrd for Anchor {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

/// Hashes what is anchored, not the address, so a hash is the same in every process.
impl Hash for Anchor {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.anchored.hash(state);
    }
}

/// The sharing is noise; an anchor prints as what it anchors.
impl fmt::Debug for Anchor {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_tuple("Anchor")
            .field(self.anchored)
            .finish()
    }
}

/// Reads an archived anchor back into the process table every other occurrence of it already uses.
pub struct InterningAnchor;

/// The field adapter: `#[archived_with(InternedAnchor)]`.
pub type InternedAnchor = curios_archive::Via<InterningAnchor>;

impl curios_archive::Proxy<&'static Arc<Anchored>> for InterningAnchor {
    type Archivable = Arc<Anchored>;

    /// Borrowed, never cloned: the archived form is the pointer the table already holds, which is what lets an image share it.
    fn to_archivable(anchored: &&'static Arc<Anchored>) -> impl std::borrow::Borrow<Arc<Anchored>> {
        *anchored
    }

    /// Through the process table, once for each run of positions that name one pointer: an image holds one pointer for each anchor, and a declaration's positions lie together in it, so most reads are of the pointer read last (`READ_LAST`).
    fn from_archivable(anchored: Arc<Anchored>) -> Result<&'static Arc<Anchored>, String> {
        READ_LAST.with(|last| {
            let mut last = last.borrow_mut();
            if let Some((read, interned)) = &*last
                && Arc::ptr_eq(read, &anchored)
            {
                return Ok(*interned);
            }

            let interned = Anchor::of(*anchored).anchored;
            *last = Some((anchored, interned));

            Ok(interned)
        })
    }
}

thread_local! {
    /// The archived pointer this thread read last, with the anchor it came back as. One entry, which holds its pointer: no other allocation takes that address while it is remembered, so the address answers for what it points at.
    static READ_LAST: RefCell<Option<(Arc<Anchored>, &'static Arc<Anchored>)>> =
        const { RefCell::new(None) };
}

/// A half-open range `[start, end)` of one text of an anchor, with the stamp of that text. `Copy`, and holds no source.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Extent {
    pub anchor: Anchor,
    /// Bytes from where the anchor's text begins.
    pub start: u32,
    pub end: u32,
    /// The stamp of the text the extent was taken in: what finds that text among its anchor's, and tells it apart from the one the anchor holds once it has changed.
    pub stamp: u32,
}

impl Extent {
    /// Whether `other` lies inside this range, of the same text.
    pub fn holds(&self, other: &Extent) -> bool {
        self.anchor == other.anchor
            && self.stamp == other.stamp
            && self.start <= other.start
            && other.end <= self.end
    }
}
