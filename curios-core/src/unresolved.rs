//! A name that did not resolve: one value, made by the stage that could not resolve it and read by whichever stage refuses for it.
//!
//! The lowering resolves every name a program writes and is the only stage that can say why one failed: which step of a path found nothing, whether what it wanted is absent or private there, and what the scope held that the reader may have meant. A name written in a declaration refuses that declaration alone, so the lowering hands the failure on rather than raising it — the name lowers to a binder nothing binds, this value is filed under that binder, and elaboration reports it where it meets the binder. A `use` that fails refuses its unit, and the lowering raises the same value itself. Either way one rendering says it, so what a reader is told of a misspelled name does not depend on where it was written.

#[cfg(test)]
mod tests;

use {
    curios_common::{Qualifier, Said, series},
    std::fmt,
};

/// What a step of a name was looked up as.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Sought {
    /// A module: a step of a path before its last, a `use` of a module, the path of a glob.
    Module,
    /// A binding: the last step of a name a term writes, a bare name.
    Binding,
    /// Either, as a `use` selector with no keyword takes whichever the module holds.
    Either,
    /// A structure, which a literal's head names.
    Structure,
}

/// Why a step found nothing it may use.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Missing {
    /// Nothing of that name stands there.
    Absent,
    /// A `let` further down the block the name is written in binds it, and a `let` is named by what follows it alone.
    Below {
        /// Whether it binds a function, which may be one of two that use each other.
        function: bool,
    },
    /// It stands there and is not `pub`, and the name was written outside the module that declares it.
    Private,
    /// It is a root only the compiler's own library may name: the step is the root, and the name stands under it for no program to write.
    Internal,
    /// It is a root the compilation mounts and the unit declared no dependency on: the step is the root, and declaring the dependency is what reaches under it.
    Undeclared,
}

/// A file that stands where a module sought would be read from, and that no `mod` line declares.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Unlinked {
    /// The file, by its path below the directory the modules around it are kept in.
    pub file: String,
    /// Whether the line that would declare it is a `pub mod`, its reader standing outside the module it would be written in.
    pub public: bool,
}

/// A name that did not resolve — see the module documentation.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Unresolved {
    /// The step that failed: the segment no lookup answered.
    pub segment: String,
    pub sought: Sought,
    /// The module the walk had reached where the step failed. `None` where the step was looked up in the scope the name was written in: a bare name, or the head of a relative path.
    pub within: Option<Qualifier>,
    pub missing: Missing,
    /// The file the module sought would be read from, where one stands there that nothing declares.
    pub unlinked: Option<Unlinked>,
    /// What the reader may have meant that the scope there holds, as it is written there: the name nearest to the one written, by `curios_common::nearest`, and after it each path to a declaration of the very name through a module in scope, `Option/some` for `some`.
    pub meant: Vec<String>,
    /// Of each unit, the shortest absolute paths the reader's may write that carry the name they reached for, each a way to what may have been meant: the failed step itself where the scope it was written in holds nothing of that name, save a path to what one of `meant` reaches, and the step after it where the failed step is a root the unit may not name. Found by the name alone, in the namespace it was sought in: a module and a declaration of one name are two things, and nothing here pairs a path with another that happens to export the same declaration.
    pub elsewhere: Vec<Qualifier>,
}

impl fmt::Display for Unresolved {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut said = Said::default();
        self.say(&mut said);

        said.fmt(formatter)
    }
}

impl Unresolved {
    /// Say why the name did not resolve onto `said`: the step that failed, in a line, then as a fact each the name most likely meant and every way to one that carries the name reached for.
    pub fn say(&self, said: &mut Said) {
        let segment = &self.segment;
        // The tag names what kind of name was missed, and the first fact which one and where.
        let (tag, missed) = match (&self.within, self.missing, self.sought) {
            (_, Missing::Internal, _) => (
                "internal name",
                format!("`{segment}` is internal to the standard library"),
            ),
            (_, Missing::Undeclared, _) => (
                "undeclared dependency",
                format!("`{segment}` is mounted by this compilation"),
            ),
            (None, _, Sought::Structure) => (
                "unknown name",
                format!("`{segment}` names no structure in scope"),
            ),
            (None, _, _) => ("unknown name", format!("`{segment}` is not in scope")),
            (Some(module), Missing::Private, _) => (
                "private name",
                format!("`{segment}` is private to `{}`", module.join()),
            ),
            // The root has no name to say the step by, so the path it would have been is named.
            (Some(module), Missing::Absent, Sought::Module) if module.is_root() => {
                ("unknown module", format!("`/{segment}` names no module"))
            }
            (Some(module), Missing::Absent, _) if module.is_root() => {
                ("unknown name", format!("`/{segment}` names nothing"))
            }
            (Some(module), Missing::Absent, Sought::Module) => (
                "unknown module",
                format!("`{}` has no module `{segment}`", module.join()),
            ),
            (Some(module), Missing::Absent | Missing::Below { .. }, _) => (
                "unknown name",
                format!("`{}` has no `{segment}`", module.join()),
            ),
        };
        said.text(tag);
        said.stating(missed);
        if let Some(Unlinked { file, public }) = &self.unlinked {
            // The module the line would be written in, which is the reader's own where the name was looked up in its scope.
            let place = match &self.within {
                None => "in this module".to_string(),
                Some(module) if module.is_root() => "at the root".to_string(),
                Some(module) => format!("in `{}`", module.join()),
            };
            let line = match public {
                true => format!("pub mod {segment}"),
                false => format!("mod {segment}"),
            };
            said.stating(format_args!(
                "`{file}` is there, and no `mod` line {place} declares it"
            ));
            said.stating(format_args!("write `{line}` {place}"));
        }
        if self.missing == Missing::Undeclared {
            said.stating("it is no declared dependency of this unit");
            // A unit no manifest states declares nothing and may name every root in scope, so whoever reads this has the manifest it names.
            said.stating("to name it, give it a `[dependencies]` row in `curios.toml`");
        }
        if let Missing::Below { function } = self.missing {
            said.stating("a `let` below binds it, and only what follows that `let` can use it");
            said.stating(match function {
                true => "move it above, or write both with `def` if each uses the other",
                false => "move that `let` above",
            });
        }
        if !self.meant.is_empty() {
            let meant = self
                .meant
                .iter()
                .map(|name| format!("`{name}`"))
                .collect::<Vec<_>>();
            said.stating(format_args!("did you mean {}?", series(&meant, "or")));
        }
        // Each by its own last segment: the name a reader reached for is the failed step itself, or, under a root they may not name, the step after it.
        for candidate in &self.elsewhere {
            for fact in candidate.reach_hint(candidate.last()) {
                said.stating(fact);
            }
        }
    }
}
