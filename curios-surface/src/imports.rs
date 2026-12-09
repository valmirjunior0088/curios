//! How a unit's names can be written, as its module system states them for elaboration and for every report: where each definition was written and what its imports bring ([`Imports`], [`InScope`]), and the paths a reader may write each declaration under ([`Spellings`], [`UnitPaths`]). No judgment of the certifier reads them, so they are the surface's, as [`Mints`](crate::Mints) is.

use {
    curios_common::{Blob, Digest, Filed, InKeyOrder, Qualifier, Records, Sorted},
    curios_core::{Extent, Global},
    std::rc::Rc,
};

/// One thing a `use` brought into a lexical scope, as it was written. Core holds only canonical names; the spelling is the text stage's, and it is what a goal report's candidate must be displayed under to be pasteable.
///
/// **A module is recorded as the module, never as its members.** `use /std/{Eq}` puts every public binding of `/std/Eq` in scope, spelled through the label, and which bindings those are is the module's to say, once (`Imports::members`): an entry for each of them here would restate one module's interface in every scope that imports it, and a declaration added to the module would change what every one of those scopes stores.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Import {
    /// A binding, under the path the reader wrote it as: `/std/Eq/cong` as `cong` after a glob or a selector.
    Binding { global: Global, spelling: String },
    /// A module, under the label it came in as: `/std/Eq` as `Eq` after `use /std/{Eq}`.
    Module { module: Qualifier, label: String },
}

/// One binding in scope, with the spelling it resolves under there: an imported binding as it was written, or a member of an imported module through the module's label.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Imported<'a> {
    pub global: Global,
    /// The label of the module the binding is reached through, where it is.
    pub through: Option<&'a str>,
    pub written: &'a str,
}

impl Imported<'_> {
    /// The path a reader writes the binding as: `cong`, or `Eq/cong` through the module's label.
    pub fn spelling(&self) -> String {
        match self.through {
            Some(label) => [label, "/", self.written].concat(),
            None => self.written.to_string(),
        }
    }
}

/// What a unit's `use` declarations brought into scope, and where. `use` is point-of-use: it binds from its own position to the end of the module body it is written in, and a nested module body starts with nothing. So each definition records the imports in scope where it was written, and the entrypoint tail records its own — what a goal inside either may be offered, spelled as it resolves there.
///
/// **By module body, persistent**: a body's imports are its own, so what a unit lowered over a baseline brought into scope is the baseline's with the bodies it lowered again placed again.
///
/// **Each body's imports and each module's offer a blob of its own** ([`ImportsEntry`]), stored apart and handed back where the scopes are restored ([`Records`]): what is archived with the unit is where each definition was written.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Imports {
    /// Each module body's imports, in the order its `use` declarations bring them in, by the body. A body that imports nothing holds none.
    #[archived_skip]
    bodies: Sorted<Qualifier, Rc<Filed<Vec<Import>>>>,
    /// Per definition, where it was written.
    #[archived_with(InKeyOrder)]
    by_item: Sorted<Global, InScope>,
    /// Where the entrypoint tail was written: the end of the root body.
    tail: InScope,
    /// The public bindings of each module an entry imports: each label with what it resolves to, by label.
    #[archived_skip]
    members: Sorted<Qualifier, Rc<Filed<Offer>>>,
    /// What each module body's `use` and `mod` lines name, where they write it ([`LineName`]), by the body: a blob of its own, apart from the body's imports, so a line's place moving moves nothing a scope reads. A body whose lines name nothing holds none.
    #[archived_skip]
    lines: Sorted<Qualifier, Rc<Filed<Vec<LineName>>>>,
}

/// A name a `use` or a `mod` line of a module body writes, where it stands in the line's text ([`Imports::lines`]): what it names, and what it is to the line ([`LineRole`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct LineName {
    pub at: Extent,
    pub names: LineNamed,
    pub role: LineRole,
}

/// What a name a line writes is to the line ([`LineName`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum LineRole {
    /// A segment of the path a `use` line walks to what it selects.
    Reaches,
    /// What a `use` line selects, or the module a glob's path names: the body's imports the selection made ([`Imports::body`]), from `from` up to `to`, the first it did not make, which bring the names it puts in scope.
    Brings { from: u32, to: u32 },
    /// The module a `mod` line declares.
    Declares,
}

/// What a name a line writes names ([`LineName`]): a declaration — a binding a selector imports, or the family or the concept whose namespace a segment reaches — or a module.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum LineNamed {
    Declaration(Global),
    Module(Qualifier),
}

/// What an imported module offers: each public label with what it resolves to, by label.
pub type Offer = Vec<(String, Global)>;

/// An entry of a unit's import scopes as a cabinet keeps it, a blob of its own bytes: a module body's imports, or what an imported module offers.
#[curios_archive::archived]
pub enum ImportsEntry {
    Body(Qualifier, Vec<Import>),
    Members(Qualifier, Offer),
    Lines(Qualifier, Vec<LineName>),
}

impl ImportsEntry {
    /// The blob this entry is stored as: its archive, and the digest of it.
    fn blob(&self) -> Result<Blob, String> {
        curios_archive::to_bytes(self).map(|bytes| Blob::of(bytes.to_vec()))
    }
}

/// Import scopes restored out of what a unit stores of them: where each definition was written, archived with the unit, and each body's imports and each module's offer a blob of its own, restored beside the digest it was found by.
impl Records for Imports {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut imports = curios_archive::from_bytes::<Imports>(table)?;
        for blob in entries {
            match curios_archive::from_bytes::<ImportsEntry>(blob.bytes.as_slice())? {
                ImportsEntry::Body(body, held) => {
                    imports
                        .bodies
                        .insert(body, Rc::new(Filed::stored(held, blob.digest)));
                }
                ImportsEntry::Members(module, offered) => {
                    imports
                        .members
                        .insert(module, Rc::new(Filed::stored(offered, blob.digest)));
                }
                ImportsEntry::Lines(body, lines) => {
                    imports
                        .lines
                        .insert(body, Rc::new(Filed::stored(lines, blob.digest)));
                }
            }
        }

        Ok(imports)
    }
}

/// Where a definition was written, as far as what is in scope there goes: its module body, and how many of the body's imports stand before it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct InScope {
    pub body: Qualifier,
    pub count: u32,
}

impl Imports {
    /// The imports in scope at `owner`'s definition, or at the entrypoint tail for a goal no definition owns, in the order they were written. A definition the lowering never snapshotted — one it synthesized, which no written goal can sit in — falls back to the tail's view.
    fn at(&self, owner: Option<&Global>) -> &[Import] {
        let in_scope = owner
            .and_then(|owner| self.by_item.get(owner))
            .unwrap_or(&self.tail);
        let body = self
            .bodies
            .get(&in_scope.body)
            .map_or(&[][..], |body| body.as_slice());

        &body[..body.len().min(in_scope.count as usize)]
    }

    /// The bindings in scope at `owner`'s definition, or at the entrypoint tail for a goal no definition owns, each under every spelling a `use` gave it there and in the order the `use`s were written: a module's members where the module was imported, by label. One binding may be listed under several spellings, all of which resolve; a reader is shown the shortest, which the text stage picks (`curios-module`'s `spell`).
    pub fn in_scope_at(&self, owner: Option<&Global>) -> impl Iterator<Item = Imported<'_>> {
        self.at(owner)
            .iter()
            .flat_map(|import| self.brought(import))
    }

    /// The modules in scope at `owner`'s definition, or at the entrypoint tail: each with the label a `use` brought it in under, which a path through it begins with.
    pub fn modules_at(&self, owner: Option<&Global>) -> impl Iterator<Item = (&Qualifier, &str)> {
        self.at(owner).iter().filter_map(|import| match import {
            Import::Module { module, label } => Some((module, label.as_str())),
            Import::Binding { .. } => None,
        })
    }

    /// Every import some body of the unit holds, body by body.
    pub fn entries(&self) -> impl Iterator<Item = &Import> {
        self.bodies.iter().flat_map(|(_, body)| body.iter())
    }

    /// Every module body that holds an import.
    pub fn bodies(&self) -> impl Iterator<Item = &Qualifier> {
        self.bodies.iter().map(|(body, _)| body)
    }

    /// The digest of each body's imports and of each module's offer, in the order a unit names them: each body's by the body, then each module's by the module. The one each was restored with or first filed under, and its blob's otherwise.
    pub fn digests(&self) -> Result<Vec<Digest>, String> {
        let bodies = self.bodies.iter().map(|(body, held)| {
            held.digest(|imports| {
                ImportsEntry::Body(*body, imports.clone())
                    .blob()
                    .map(|blob| blob.digest)
            })
        });
        let members = self.members.iter().map(|(module, held)| {
            held.digest(|offered| {
                ImportsEntry::Members(*module, offered.clone())
                    .blob()
                    .map(|blob| blob.digest)
            })
        });
        let lines = self.lines.iter().map(|(body, held)| {
            held.digest(|lines| {
                ImportsEntry::Lines(*body, lines.clone())
                    .blob()
                    .map(|blob| blob.digest)
            })
        });

        bodies.chain(members).chain(lines).collect()
    }

    /// The entries `wanted` asks for, as the blobs a cabinet keeps them as, each archived now.
    pub fn blobs(&self, wanted: &dyn Fn(&Digest) -> bool) -> Result<Vec<Blob>, String> {
        let digests = self.digests()?;
        let entries = self
            .bodies
            .iter()
            .map(|(body, held)| ImportsEntry::Body(*body, Vec::clone(held)))
            .chain(
                self.members
                    .iter()
                    .map(|(module, held)| ImportsEntry::Members(*module, Vec::clone(held))),
            )
            .chain(
                self.lines
                    .iter()
                    .map(|(body, held)| ImportsEntry::Lines(*body, Vec::clone(held))),
            );

        digests
            .iter()
            .zip(entries)
            .filter(|(digest, _)| wanted(digest))
            .map(|(_, entry)| entry.blob())
            .collect()
    }

    /// The imports the module body `body` holds, in the order they were written.
    pub fn body(&self, body: &Qualifier) -> &[Import] {
        self.bodies
            .get(body)
            .map_or(&[][..], |body| body.as_slice())
    }

    /// What the `use` and `mod` lines of the module body `body` name, in the order they are written.
    pub fn lines(&self, body: &Qualifier) -> &[LineName] {
        self.lines
            .get(body)
            .map_or(&[][..], |lines| lines.as_slice())
    }

    /// The name of the `use` line that brought the binding `label` into scope at `owner`'s definition, or at the entrypoint tail: the selection, or the glob's module, whose imports hold the binding a bare `label` resolves to there ([`LineRole::Brings`]). `None` where no `use` line of the body brought one.
    pub fn bringing(&self, owner: Option<&Global>, label: &str) -> Option<&LineName> {
        let body = owner
            .and_then(|owner| self.by_item.get(owner))
            .unwrap_or(&self.tail)
            .body;
        let index = self.at(owner).iter().position(
            |import| matches!(import, Import::Binding { spelling, .. } if spelling == label),
        )?;
        let index = u32::try_from(index).ok()?;

        self.lines(&body).iter().find(
            |line| matches!(line.role, LineRole::Brings { from, to } if from <= index && index < to),
        )
    }

    /// The greatest body whose lines name something, in the modules' order.
    pub fn last_lined(&self) -> Option<&Qualifier> {
        self.lines.last().map(|(body, _)| body)
    }

    /// The greatest body below `body` whose lines name something, in the modules' order.
    pub fn lined_before(&self, body: &Qualifier) -> Option<&Qualifier> {
        self.lines.before(body).map(|(body, _)| body)
    }

    /// Every name some body's lines write, body by body.
    pub fn every_line(&self) -> impl Iterator<Item = &LineName> {
        self.lines.iter().flat_map(|(_, lines)| lines.iter())
    }

    /// Record that the `use` and `mod` lines of the module body `body` name `lines`, in place of what they named.
    pub fn hold_lines(&mut self, body: Qualifier, lines: Vec<LineName>) {
        match lines.is_empty() {
            true => {
                self.lines.remove(&body);
            }
            false => self.lines.insert(body, Rc::new(Filed::new(lines))),
        }
    }

    /// Forget what `module` offers, no body importing it any longer.
    pub fn withdraw(&mut self, module: &Qualifier) {
        self.members.remove(module);
    }

    /// Every binding some scope of the unit has imported, under each spelling it was imported by.
    pub fn everywhere(&self) -> impl Iterator<Item = Imported<'_>> {
        self.entries().flat_map(|import| self.brought(import))
    }

    /// Record that the module body `body` holds `imports`, in the order they were written, in place of what it held.
    pub fn hold(&mut self, body: Qualifier, imports: Vec<Import>) {
        match imports.is_empty() {
            true => {
                self.bodies.remove(&body);
            }
            false => self.bodies.insert(body, Rc::new(Filed::new(imports))),
        }
    }

    /// Record that the definition `owner` was written at `in_scope`.
    pub fn scope(&mut self, owner: Global, in_scope: InScope) {
        self.by_item.insert(owner, in_scope);
    }

    /// Record that the entrypoint tail was written at `in_scope`.
    pub fn scope_tail(&mut self, in_scope: InScope) {
        self.tail = in_scope;
    }

    /// Where `owner` was written, where it was recorded.
    pub fn scoped(&self, owner: &Global) -> Option<InScope> {
        self.by_item.get(owner).copied()
    }

    /// Record where `owner` was written under `renamed` instead.
    pub fn rename(&mut self, owner: &Global, renamed: Global) {
        if let Some(in_scope) = self.by_item.remove(owner) {
            self.by_item.insert(renamed, in_scope);
        }
    }

    /// Forget where `owner` was written.
    pub fn forget(&mut self, owner: &Global) {
        self.by_item.remove(owner);
    }

    /// Record that `module`, an imported module, offers `members`, by label, in place of what it offered.
    pub fn offer(&mut self, module: Qualifier, members: Vec<(String, Global)>) {
        self.members.insert(module, Rc::new(Filed::new(members)));
    }

    /// The bindings `import` brings into scope: itself, or the members of the module it names.
    pub fn brought<'a>(&'a self, import: &'a Import) -> impl Iterator<Item = Imported<'a>> {
        let (binding, members) = match import {
            Import::Binding { global, spelling } => (
                Some(Imported {
                    global: *global,
                    through: None,
                    written: spelling,
                }),
                None,
            ),
            Import::Module { module, label } => (
                None,
                self.members.get(module).map(|members| (label, &***members)),
            ),
        };

        binding
            .into_iter()
            .chain(members.into_iter().flat_map(|(label, members)| {
                members.iter().map(move |(written, global)| Imported {
                    global: *global,
                    through: Some(label),
                    written,
                })
            }))
    }
}

/// How a unit's names can be written, and where: what each definition's `use` lines brought into scope, and every absolute path a unit of its scope gives each global — its declaration path and each re-export, with the subtrees whose modules may name it. The text stage makes one where a report asks, because only the text stage sees re-exports and visibility, and no unit stores one; a report reads it to spell a global the way resolution would find it from where the reader stands, by the text stage's `spell`: the reverse of resolution is written beside it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Spellings {
    pub imports: Imports,
    /// The paths each unit in scope gives a global, in dependency order, the reader's own unit last.
    pub units: Vec<UnitPaths>,
    /// The prefixes in scope the reader's unit may not name: a path under one is written nowhere in it.
    pub closed: Vec<Qualifier>,
}

/// Each global's paths in one unit — a declaration of the unit's own at its own path first, then each path a module of the unit exports it at, by path: persistent, so a unit compiled over another holds the other's with the paths of what changed replaced.
pub type Paths = Sorted<Global, Rc<Vec<WritablePath>>>;

/// The absolute paths one unit gives each global, as a reader's unit holds them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnitPaths {
    /// Each global's paths in the unit ([`Paths`]). Made once for the unit and shared by every reader, so nothing in it is a reader's.
    pub paths: Rc<Paths>,
    /// Each module the unit exports at a path other than its own: a module exported carries its public members with it, so a member is reached from the export's path down as it is from its own module's.
    pub modules: Rc<Vec<ModuleExport>>,
    /// Whether the unit is the reader's own, where a module may also reach a path relatively, through its own declarations.
    pub own: bool,
}

/// One path a unit exports a module at, other than the module's own, and who may write it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModuleExport {
    pub module: Qualifier,
    pub at: WritablePath,
}

/// One absolute path reaching a global, and who may write it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WritablePath {
    pub path: Qualifier,
    /// The subtree roots whose modules may name the path — a non-`pub` declaration's own module, a `pub` one's module's audience.
    pub audience: Vec<Qualifier>,
}
