//! What a name is written by: a [`Qualifier`], the path of a scope, and an [`Authored`], the name of a declaration, which is the scope it stands in and its label there. They are what the resolution tables key on, and what the elaborator tracks a declaration and its use site by, without re-deriving structure from a flattened string. They live in the shared leaf every pipeline crate depends on because they depend on nothing of the core calculus.
//!
//! **A qualifier is a copyable identity.** Its segments are interned once per process — one allocation per distinct path, never freed — and a qualifier is a `&'static` reference to that allocation, so copying one is copying a pointer, two equal qualifiers share it, and one can cross a thread. The archive reads a path back through the same table, by its archived segments where they lie ([`Interned`]). Why the segments are shared at all, and why no structural hash is cached on top, is `README.md`'s; the restore half of the interning figure is retaken by the bench's `stored_prelude_measurements`, which is where a figure for it belongs.
//!
//! **What a segment may spell lives here too**, as [`is_identifier`] here and [`is_reserved`](crate::is_reserved) beside it, rather than inside the lexer: `curios-surface` refuses a reserved word when it parses a path, and `curios-package` refuses one when it parses the name a package declares for itself, and one statement below both keeps those two refusals the same refusal — `README.md`'s decision.

#[cfg(test)]
mod tests;

use {
    curios_archive::Segments,
    curios_unicode::{is_alphabetic, is_numeric},
    std::{
        borrow::Borrow,
        cmp::Ordering,
        collections::HashMap,
        fmt,
        hash::{Hash, Hasher},
        ptr,
        sync::{LazyLock, Mutex, PoisonError},
    },
};

/// The characters an identifier may spell beyond the alphanumerics.
const CHARACTERS: &[char] = &['_'];

/// Whether `character` may appear in an identifier: one the Unicode Character Database the toolchain pins calls alphabetic or a number, as `curios-unicode` reads it, so a name is read by the same table a program reads a character by.
pub fn is_identifier_char(character: char) -> bool {
    CHARACTERS.contains(&character) || is_alphabetic(character) || is_numeric(character)
}

/// Whether `character` may begin an identifier: a digit may not, since a word that begins with one is read as a number wherever a term stands, and a name no term can read names nothing.
pub fn is_identifier_start(character: char) -> bool {
    CHARACTERS.contains(&character) || is_alphabetic(character)
}

/// Whether `word` spells an identifier: a non-empty run of [`is_identifier_char`] whose first is an [`is_identifier_start`].
pub fn is_identifier(word: &str) -> bool {
    word.chars().next().is_some_and(is_identifier_start) && word.chars().all(is_identifier_char)
}

/// The path of a scope, a module or the namespace a family or a concept opens: the segment sequence from the module root (see the module docs above for why it lives in this crate). It is as well a path somebody wrote, which may name a module, a declaration or both until it is resolved. The empty qualifier *is* the root, not a degenerate case.
///
/// **A reference to the one allocation of its path**, interned once per process. A qualifier is copied and compared far more often than it is built: every reference in every Core term names a declaration, held as one ([`Authored`]), and the mentions memoized on every node are keyed by them, so an owned clone would put the cost on the certifier's hottest structure, and a shared `Rc` would keep every term on one thread. Interning makes a copy a pointer copy and equality a pointer comparison — exact rather than a fast path, since two equal paths are one allocation.
#[derive(Clone, Copy)]
#[curios_archive::archived(key)]
pub struct Qualifier {
    /// Archived as the bare segment sequence, so its derived comparisons agree with the live ones by construction; read back through the process table — see [`Interned`].
    #[archived_with(Interned)]
    segments: &'static Vec<String>,
}

/// Every path this process has named, keyed by its segments. See the `interner` module for why nothing is freed.
static PATHS: LazyLock<Mutex<HashMap<PathKey, &'static Vec<String>>>> =
    LazyLock::new(|| Mutex::new(HashMap::new()));

/// The segments of a path, as the table is asked for one: a path in hand, or one an archive holds where it lies.
trait Spelling {
    fn count(&self) -> usize;
    fn segment(&self, index: usize) -> &str;
}

/// The segments of a path in hand.
struct InHand<'a>(&'a [String]);

impl Spelling for InHand<'_> {
    fn count(&self) -> usize {
        self.0.len()
    }

    fn segment(&self, index: usize) -> &str {
        &self.0[index]
    }
}

impl Spelling for Vec<String> {
    fn count(&self) -> usize {
        self.len()
    }

    fn segment(&self, index: usize) -> &str {
        &self[index]
    }
}

/// The segments an archive holds, read where they lie.
struct Archived<'a>(&'a dyn Segments);

impl Spelling for Archived<'_> {
    fn count(&self) -> usize {
        self.0.count()
    }

    fn segment(&self, index: usize) -> &str {
        self.0.segment(index)
    }
}

/// Hashed segment by segment, so a path in hand and the same path an archive holds hash alike, whichever form the table is asked with.
impl Hash for dyn Spelling + '_ {
    fn hash<H: Hasher>(&self, state: &mut H) {
        state.write_usize(self.count());
        for index in 0..self.count() {
            state.write(self.segment(index).as_bytes());
            state.write_u8(0xff);
        }
    }
}

impl PartialEq for dyn Spelling + '_ {
    fn eq(&self, other: &Self) -> bool {
        self.count() == other.count()
            && (0..self.count()).all(|index| self.segment(index) == other.segment(index))
    }
}

impl Eq for dyn Spelling + '_ {}

/// A path the table holds, as it keys it: borrowed as its segments, so a lookup by segments that lie in an archive builds nothing.
#[derive(Clone, Copy)]
struct PathKey(&'static Vec<String>);

impl Hash for PathKey {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self.0 as &dyn Spelling).hash(state);
    }
}

impl PartialEq for PathKey {
    fn eq(&self, other: &Self) -> bool {
        (self.0 as &dyn Spelling) == (other.0 as &dyn Spelling)
    }
}

impl Eq for PathKey {}

impl<'a> Borrow<dyn Spelling + 'a> for PathKey {
    fn borrow(&self) -> &(dyn Spelling + 'a) {
        self.0
    }
}

/// The one allocation of the path `spelling` spells, made only when this process has not named the path before.
///
/// A poisoned lock is taken as it stands, for the reason the `interner` module gives.
fn interned_spelling(spelling: &dyn Spelling) -> &'static Vec<String> {
    let mut paths = PATHS.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(&held) = paths.get(spelling) {
        return held;
    }
    let held: &'static Vec<String> = Box::leak(Box::new(
        (0..spelling.count())
            .map(|index| spelling.segment(index).to_string())
            .collect(),
    ));
    paths.insert(PathKey(held), held);

    held
}

/// The one allocation of the path `segments` spells, copied into the table only when this process has not named the path before.
fn interned(segments: &[String]) -> &'static Vec<String> {
    interned_spelling(&InHand(segments))
}

/// The default qualifier is the root, which is a legitimate value.
impl Default for Qualifier {
    fn default() -> Self {
        Self::empty()
    }
}

impl Qualifier {
    fn of(segments: Vec<String>) -> Self {
        Self {
            segments: interned(&segments),
        }
    }

    fn segments_slice(&self) -> &'static [String] {
        self.segments.as_slice()
    }
}

/// Identity is the segment sequence, and interning makes the allocation answer for it: two qualifiers with equal segments are one allocation.
impl PartialEq for Qualifier {
    fn eq(&self, other: &Self) -> bool {
        ptr::eq(self.segments, other.segments)
    }
}

impl Eq for Qualifier {}

/// Ordered by segments, never by address, so every ordered map and every sorted report comes out the same in every process; the shared allocation only answers equality sooner.
impl Ord for Qualifier {
    fn cmp(&self, other: &Self) -> Ordering {
        match ptr::eq(self.segments, other.segments) {
            true => Ordering::Equal,
            false => self.segments.cmp(other.segments),
        }
    }
}

impl PartialOrd for Qualifier {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

/// Hashes the segments, not the address, so a hash is the same in every process — a term's structural hash is taken over the qualifiers it names.
impl Hash for Qualifier {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.segments.hash(state);
    }
}

/// The sharing is noise; a qualifier prints as its segments.
impl fmt::Debug for Qualifier {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_tuple("Qualifier")
            .field(&self.segments)
            .finish()
    }
}

impl Qualifier {
    /// The root qualifier — no segments. The identity for `with`, and a legitimate value (e.g. `Context::island` for items of the entry module), not an error state.
    pub fn empty() -> Self {
        Self::of(Vec::new())
    }

    /// This qualifier extended by one child `segment` — descending one module level.
    pub fn with(&self, segment: &str) -> Self {
        Self::of(
            self.segments_slice()
                .iter()
                .cloned()
                .chain([segment.to_string()])
                .collect(),
        )
    }

    /// The path as a report or a printed program spells it: `/`-joined with a leading `/`, and the empty string for the root. Rendering alone: a definition is keyed by the qualifier, and nothing reads a path back out of this.
    pub fn join(&self) -> String {
        // The root joins to the empty string, not a bare `/`, so a name under it still opens with one `/`.
        match self.segments_slice().is_empty() {
            true => String::new(),
            false => format!("/{}", self.segments_slice().join("/")),
        }
    }

    /// Whether this *is* the module root — no segments. A predicate rather than an `is_empty` on the segment list, so a caller asking a structural question never has to reach for the text to ask it.
    pub fn is_root(&self) -> bool {
        self.segments.is_empty()
    }

    /// Whether this is exactly one segment — a root-level name, whose `head` and `last` coincide.
    pub fn is_single(&self) -> bool {
        self.segments_slice().len() == 1
    }

    /// The leading (root) segment. Panics on the empty qualifier.
    pub fn head(&self) -> &str {
        &self.segments_slice()[0]
    }

    /// The final segment: the label its parent holds a scope under. Panics on the empty qualifier.
    pub fn last(&self) -> &str {
        self.segments_slice()
            .last()
            .expect("a qualifier whose last segment is read has one")
    }

    /// The segments in order, as `&str`.
    pub fn iter(&self) -> impl Iterator<Item = &str> {
        self.segments_slice().iter().map(String::as_str)
    }

    /// The raw segment list.
    pub fn segments(&self) -> &'static [String] {
        self.segments_slice()
    }

    /// The scope this one stands in: everything but the last segment. `[a, b, c]` → `[a, b]`; a single-segment or already-empty qualifier drops to empty.
    pub fn without_last(&self) -> Qualifier {
        let segments = self.segments_slice();

        Self {
            segments: interned(&segments[..segments.len().saturating_sub(1)]),
        }
    }

    /// The declaration this scope holds under `label`.
    pub fn declaring(&self, label: &str) -> Authored {
        Authored {
            path: self.with(label),
        }
    }

    /// The two facts a report adds under an unresolved `written` that this qualifier could have meant, what it is and how it is written: by its absolute path, or by its label once that is imported. Every report of a name not found spells the way out with these, so no two of them drift.
    pub fn reach_hint(&self, written: &str) -> [String; 2] {
        let module = self.without_last().join();

        [
            format!("`{written}` is `{}`", self.join()),
            format!("write it absolute, or `use {module}/{{{written}}}`"),
        ]
    }

    /// Whether this qualifier lies within `ancestor`'s subtree — equal to it, or nested below it at any depth. The comparison is segment-wise, not textual, so `/Foobar` is not within `/Foo`; the empty qualifier is the root, and every qualifier lies within it.
    ///
    /// This is the visibility rule itself: a declaration written without `pub` in module `M` is visible exactly to the modules within `M`. Whether a declaration lies within a module is asked of the scope it stands in ([`Authored::scope`]).
    pub fn is_within(&self, ancestor: &Qualifier) -> bool {
        let (here, there) = (self.segments_slice(), ancestor.segments_slice());
        here.len() >= there.len() && here.iter().zip(there).all(|(here, there)| here == there)
    }
}

impl<S, I> From<I> for Qualifier
where
    S: Into<String>,
    I: IntoIterator<Item = S>,
{
    fn from(iter: I) -> Self {
        Self::of(iter.into_iter().map(Into::into).collect())
    }
}

/// A declaration's name: the scope it stands in, a module's or the namespace a family or a concept opens, and its own label there, the last segment of its path.
///
/// **No scope's path, though it is written as one.** A module and a declaration are two namespaces beside each other, so a program's `struct sys` and the module `/sys` are at one path and are two things. What a declaration lies within is asked of the scope it stands in ([`Authored::scope`]): its own path would answer that `struct sys` lies in `/sys`, so this type offers no such question.
///
/// Held over the one interned path, so it is copied, compared, ordered, hashed and archived as a [`Qualifier`] of the same segments is.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(key)]
pub struct Authored {
    path: Qualifier,
}

impl fmt::Debug for Authored {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_tuple("Authored")
            .field(&self.path.segments)
            .finish()
    }
}

impl Authored {
    /// `path`, as somebody wrote it, taken for a declaration's: `None` for the root, which is no declaration's.
    pub fn read(path: Qualifier) -> Option<Self> {
        (!path.is_root()).then_some(Self { path })
    }

    /// The scope it stands in: the module that declares it, or the namespace of the family or the concept it is a member of.
    pub fn scope(&self) -> Qualifier {
        self.path.without_last()
    }

    /// Its own name in its scope.
    pub fn label(&self) -> &str {
        self.path.last()
    }

    /// The scope it opens where it is a family or a concept, whose constructors or methods stand in it.
    pub fn opens(&self) -> Qualifier {
        self.path
    }

    /// The family it is a constructor of or the concept it is a method of, where it is either: the declaration that opens the scope it stands in. `None` for one that stands at the root, which no declaration opens.
    pub fn owner(&self) -> Option<Authored> {
        Self::read(self.scope())
    }

    /// Its constructor or its method `label`, where it is a family or a concept: what [`Authored::owner`] answers back.
    pub fn member(&self, label: &str) -> Authored {
        self.opens().declaring(label)
    }

    /// The labels that lead down to it from `module`, its own the last: `None` where it stands neither in `module` nor below it.
    pub fn below(&self, module: &Qualifier) -> Option<&'static [String]> {
        let (here, there) = (self.segments(), module.segments());

        (here.len() > there.len() && here.starts_with(there)).then(|| &here[there.len()..])
    }

    /// The name the labels that lead down to it from `module` spell from `at` instead: what an export of `module` at the path `at` shows it as. `None` where it stands neither in `module` nor below it.
    pub fn shown_at(&self, module: &Qualifier, at: &Qualifier) -> Option<Authored> {
        let (label, scopes) = self.below(module)?.split_last()?;
        let scope = scopes.iter().fold(*at, |scope, label| scope.with(label));

        Some(scope.declaring(label))
    }

    /// Its path as a report or a printed program spells it ([`Qualifier::join`]).
    pub fn join(&self) -> String {
        self.path.join()
    }

    /// The segments of its path, its label the last.
    pub fn segments(&self) -> &'static [String] {
        self.path.segments()
    }
}

/// Spelled segment by segment, its label the last. A name of no segments does not compile: the root is no declaration's.
impl<S: Into<String>, const COUNT: usize> From<[S; COUNT]> for Authored {
    fn from(segments: [S; COUNT]) -> Self {
        const { assert!(COUNT > 0, "a declaration's name has a label") };

        Self {
            path: Qualifier::from(segments),
        }
    }
}

/// Reads an archived qualifier back into the process table every other occurrence of the same path already uses, found by the archived segments where they lie, so an occurrence of a path the process has named allocates nothing.
///
/// The archived bytes are the bare segment sequence, so the live representation is no part of the archive format. The fixed prelude's Core carries on the order of a hundred thousand qualifier occurrences drawn from a couple of thousand distinct paths, and reading each back through the table where it lies is what keeps that a couple of thousand allocations, made once each.
pub struct Interning;

/// The field adapter: `#[archived_with(Interned)]`.
pub type Interned = curios_archive::BySpelling<Interning>;

impl curios_archive::Spelled<&'static Vec<String>> for Interning {
    /// Borrowed, never cloned: the archived form is the `Vec` the table already holds, which is why the table holds a `Vec` rather than a slice.
    fn spelling(path: &&'static Vec<String>) -> impl Borrow<Vec<String>> {
        *path
    }

    /// The interning happens here, on the way in — the direction [`Interning`] is for.
    fn read(spelling: &dyn Segments) -> Result<&'static Vec<String>, String> {
        Ok(interned_spelling(&Archived(spelling)))
    }
}
