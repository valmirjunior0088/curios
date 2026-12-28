use {
    curios_common::{About, Code, OsError, Qualifier, Report, Said, Span},
    curios_parse::ParserError,
    curios_surface::Unread,
    std::{fmt, io, path::PathBuf},
};

/// Everything that can go wrong between a parsed surface tree and a core module: module discovery and loading, `use`/name resolution and visibility, and the structural checks `into_core` lowering enforces. As an error propagates it is wrapped in `Located` with the *innermost* relevant span (`at` never overwrites an existing location), which [`Error::format`] renders as a source snippet.
#[derive(Debug)]
pub enum Error {
    /// A name that did not resolve: the one refusal of a step of a path, a `use` selector or a relative head that finds nothing it may use — see `curios_core::Unresolved`, which says what failed and renders it. A step into a root the unit may not name is one of these: a root only the compiler supplies (`sys`), whose roster is the compiler's own vocabulary with no compatibility promise (`curios_common::RootKind::Internal` says why), and a prefix the compilation mounts and the unit never declared a dependency on. Raised for a `use`, which refuses its unit; a name written in a declaration hands the same value to elaboration instead (`Error::into_unresolved`). `leaf` is whether the step that failed is the last segment of the name it was written in, which is what a report of a `use m/{a}` is placed by.
    Unresolved {
        failure: Box<curios_core::Unresolved>,
        leaf: bool,
    },
    ModuleNotFound {
        path: String,
    },
    /// A `pub use` in an inductive's declaring module attempted to expose the constructors of a representation-private inductive.
    OpaqueConstructorsCannotBeReExported {
        induct_decl: String,
    },
    /// Two units claim one prefix: two mounted at it, or one mounted at it and the other with an item at the compilation root that opens a namespace of its name. Both are the same collision seen from a different side, and both name both parties — a reader has to know which two things to change, and only the mount table knows both.
    ///
    /// A prefix *is* a package's canonical name, so naming the prefixes is naming the packages.
    MountCollision {
        /// What the unit being compiled claims, and how it claims it.
        claim: String,
        /// The prefix already claimed.
        claimed: String,
        /// Whether an item claims it, which its author may name otherwise, and not a mount.
        item: bool,
    },
    /// A scope is given one module under one label twice: by two `use` selectors, or by a `use` beside a declaration of the module's own. `first` is where the label was claimed by the claim that stood when this one was refused, where that claim was written.
    QualifierConflict {
        qualifier: String,
        first: Option<Span>,
    },
    /// [`Error::QualifierConflict`] for a binding.
    BindingConflict {
        label: String,
        first: Option<Span>,
    },
    /// A module declares one name twice. About the name occupying a slot rather than about `pub`, which is why neither declaration's visibility appears: two private `let`s collide exactly as two public ones do.
    DuplicateDeclaration {
        label: String,
    },
    /// A structure declares one field label twice. Distinct from [`Error::DuplicateDeclaration`] because a field is not a module declaration: it occupies a slot in the structure's telescope, which is what the message says and what a reader has to look at.
    DuplicateField {
        label: String,
    },
    /// A structure of several plain fields declares one with no name: a literal and a pattern write each field by its name, so nothing could write this one.
    UnnamedField,
    ExportConflict {
        label: String,
    },
    CyclicReExport {
        label: String,
    },
    /// A witness's signature writes a dictionary for its concept. A witness is declared at the dictionary resolution finds, which no key reads, so one written would be a second at its key.
    WitnessDictionary,
    /// A `pub` item's declared signature references an item that is not itself publicly reachable. Cross-module references are vetted during resolution; this closes the two privately-resolvable paths (the item's own module and its own private child modules).
    PrivateItemInPublicInterface {
        item: String,
        referent: String,
        /// The module that keeps the referent from the item's readers, where the referent is exposed to all of that module's and the module is the declaration written without `pub`.
        behind: Option<String>,
    },
    /// [`Error::PrivateItemInPublicInterface`] for a constructor of a family whose representation is private: what keeps it from the item's readers is the family's second `pub`, and no module's.
    ConstructorInPublicInterface {
        item: String,
        constructor: String,
        family: String,
    },
    /// A `Sort` written where no caller states it. A sort left open is a parameter of a top-level declaration, stated at each use of it, so the word stands in the signature of a `def`, an `induct` or a `struct` and nowhere else.
    SortOutsideSignature {
        /// What it was written in instead.
        site: &'static str,
    },
    /// An arm whose alternatives do not all bind the same names: `name` is bound by one of them and not by the alternative the refusal stands at. The arm's body reads each name it binds, in each alternative.
    MatchAlternativeNames {
        name: String,
    },
    /// A `let` in a block whose own type or value writes `name`, which it binds. Only what follows a binding names it, so the name stands for nothing there; and an outer binding of the name is not read in its place, or a function meant to call itself would call another.
    BindingNamesItself {
        name: String,
        /// Whether another binding of the name is in scope, which the reader may have meant.
        another: bool,
        /// Whether what the name is bound to is a function, which the reader may have meant to call itself.
        function: bool,
    },
    /// A `!` in a match's guard. A guard decides which arm is taken, so it holds no action: one is bound inside the arm that tests it.
    GuardHoldsAction,
    ModuleLoadFailed {
        module: Qualifier,
        cause: Box<LoadError>,
    },
    /// Two modules of a unit keep their own modules in one directory, as two do whose directories are links to one. Refused where `module` reads from it, `keeper` having read from it first.
    SharedDirectory {
        module: Qualifier,
        keeper: Qualifier,
        directory: PathBuf,
    },
    Located {
        span: Span,
        error: Box<Error>,
    },
}

impl Error {
    /// Whether the refusal is about the *last* segment of the path it was raised for, rather than about the path that reaches it.
    ///
    /// A `use m/{a, b}` member is written apart from its group's path, so the two halves have separate spans ([`Name::leaf_span`](curios_surface::Name::leaf_span)) and only the refusal knows which one it is talking about: `use /nope/{a}` cannot find `/nope` and `use /std/{nope}` cannot find `nope` in it.
    pub(crate) fn names_the_leaf(&self) -> bool {
        match self {
            Self::Located { error, .. } => error.names_the_leaf(),
            Self::Unresolved { leaf, .. } => *leaf,
            Self::QualifierConflict { .. } | Self::BindingConflict { .. } => true,
            _ => false,
        }
    }

    /// The refusal of a name that did not resolve — see [`Error::Unresolved`].
    pub(crate) fn unresolved(failure: curios_core::Unresolved, leaf: bool) -> Self {
        Self::Unresolved {
            failure: Box::new(failure),
            leaf,
        }
    }

    /// What failed, where this is the refusal of a name that did not resolve, and the error back where it is any other: a name written in a declaration hands the failure on to elaboration, and nothing else is the declaration's alone to answer for.
    pub(crate) fn into_unresolved(self) -> Result<curios_core::Unresolved, Self> {
        match self {
            Self::Unresolved { failure, .. } => Ok(*failure),
            Self::Located { span, error } => {
                error.into_unresolved().map_err(|error| Self::Located {
                    span,
                    error: Box::new(error),
                })
            }
            error => Err(error),
        }
    }

    pub(crate) fn at(self, span: Span) -> Self {
        match self {
            Self::Located { .. } => self,
            error => Self::Located {
                span,
                error: Box::new(error),
            },
        }
    }

    /// The error as data: what it says, at the span `Located` wraps it in when one does — except a module that failed to parse, whose report is the parser's own, in the module's file rather than at the `mod` line that asked for it, with the fact of which module the file was read as.
    pub fn report(&self) -> Report {
        let report = match self {
            Self::Located { span, error } => error
                .parse_failure()
                .unwrap_or_else(|| Report::of(Some(span.clone()), error.said())),
            error => error
                .parse_failure()
                .unwrap_or_else(|| Report::of(None, error.said())),
        };

        // "Also" and not "first": a module's declarations are in scope before any of its `use` lines is read, so the claim that stood first may be written below the one refused.
        match self.other_claim() {
            Some((label, other)) => report.noting(
                other.clone(),
                format!("`{label}` is also brought into scope here"),
            ),
            None => report,
        }
    }

    /// The label a conflict is about and where its other claim stands, where that claim was written: the second place its report is about.
    fn other_claim(&self) -> Option<(&str, &Span)> {
        match self {
            Self::Located { error, .. } => error.other_claim(),
            Self::QualifierConflict {
                qualifier: label,
                first,
            }
            | Self::BindingConflict { label, first } => Some((label, first.as_ref()?)),
            _ => None,
        }
    }

    /// The nested parser's report, in the module's own file, with the fact of which module the file was read as where it is not the root's own, when this is a module that failed to parse.
    fn parse_failure(&self) -> Option<Report> {
        let Self::ModuleLoadFailed { module, cause } = self else {
            return None;
        };
        let LoadError::Parse(error) = &**cause else {
            return None;
        };
        let mut report = error.report();
        report.facts.extend(read_as(module));

        Some(report)
    }

    /// Renders the error for the user: its report as a block, with the pane its span points at when the error is `Located`. Callers should prefer this over `to_string()`, which prints the tag and the facts alone. [`report`](Self::report) rendered, so the two cannot disagree about where.
    pub fn format(&self) -> String {
        self.report().render()
    }
}

impl fmt::Display for Error {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.said().fmt(formatter)
    }
}

impl Error {
    /// What the error says: its sentence, and each fact beneath it.
    pub fn said(&self) -> Said {
        let mut said = Said::default();
        self.say(&mut said);

        said
    }

    /// Say the error onto `f`.
    fn say(&self, f: &mut Said) {
        match self {
            Error::Unresolved { failure, .. } => failure.say(f),
            Error::ModuleNotFound { path } => {
                f.text("unknown module");
                f.stating(format_args!("not found: {}", Code(path)));
            }
            Error::OpaqueConstructorsCannotBeReExported { induct_decl } => {
                f.text("private representation");
                f.stating(format_args!(
                    "the constructors of `{induct_decl}` cannot be re-exported"
                ));
                f.stating("mark its representation public, `: pub Type` or `: pub Prop`");
            }
            Error::MountCollision {
                claim,
                claimed,
                item,
            } => {
                f.text("prefix collision");
                f.stating(format_args!(
                    "{claim} collides with `{claimed}`, claimed by a unit already in scope"
                ));
                f.stating("a prefix belongs to exactly one unit");
                if *item {
                    f.stating("give it another name");
                }
            }
            Error::PrivateItemInPublicInterface {
                item,
                referent,
                behind: None,
            } => {
                f.text("private item exposed");
                f.stating(format_args!(
                    "the public `{item}` names the private `{referent}` in its signature"
                ));
                f.stating(format_args!(
                    "mark `{referent}` `pub`, or make `{item}` private"
                ));
            }
            Error::PrivateItemInPublicInterface {
                item,
                referent,
                behind: Some(module),
            } => {
                f.text("private item exposed");
                f.stating(format_args!(
                    "the public `{item}` names `{referent}` in its signature"
                ));
                f.stating(format_args!(
                    "`{referent}` is in the private module `{module}`"
                ));
                f.stating(format_args!("mark `{module}` `pub`, re-export `{referent}` beside `{item}`, or make `{item}` private"));
            }
            Error::ConstructorInPublicInterface {
                item,
                constructor,
                family,
            } => {
                f.text("private representation exposed");
                f.stating(format_args!(
                    "the public `{item}` names `{constructor}` in its signature"
                ));
                f.stating(format_args!(
                    "the representation of `{family}` is private to its declaring module and its descendants"
                ));
                f.stating(format_args!("build the value in a function that is seen where `{item}` is, make `{item}` private, or mark the representation of `{family}` public, `: pub Type` or `: pub Prop`"));
            }
            Error::QualifierConflict { qualifier, .. } => {
                f.text("name conflict");
                f.stating(format_args!(
                    "`{qualifier}` already names a module in this scope"
                ));
            }
            Error::BindingConflict { label, .. } => {
                f.text("name conflict");
                f.stating(format_args!("`{label}` is already in scope here"));
            }
            Error::DuplicateDeclaration { label } => {
                f.text("duplicate declaration");
                f.stating(format_args!("`{label}` is already declared in this module"));
            }
            Error::DuplicateField { label } => {
                f.text("duplicate field");
                f.stating(format_args!(
                    "`{label}` is already a field of this structure"
                ));
            }
            Error::UnnamedField => {
                f.text("unnamed field");
                f.stating("a structure of several fields names each of them");
                f.stating("write it `label: ...`");
            }
            Error::ExportConflict { label } => {
                f.text("name conflict");
                f.stating(format_args!("`{label}` is exported twice"));
            }
            Error::CyclicReExport { label } => {
                f.text("re-export cycle");
                f.stating(format_args!(
                    "`{label}` is re-exported in a cycle that reaches no declaration"
                ));
            }
            Error::WitnessDictionary => {
                f.text("misplaced dictionary");
                f.stating("a witness's signature writes a `use` argument");
                f.stating("a witness is declared at the dictionary resolution finds for its concept, the one at its key");
                f.stating("delete it, or write what holds of another dictionary as a value of the concept");
            }
            Error::SortOutsideSignature { site } => {
                f.text("misplaced sort");
                f.stating(format_args!("`Sort` stands in {site}"));
                f.stating("it is left to a caller, so it is written in the signature of a `def`, an `induct` or a `struct`");
            }
            Error::MatchAlternativeNames { name } => {
                f.text("missing binder");
                f.stating(format_args!(
                    "`{name}` is bound by another alternative of this arm and not by this one"
                ));
                f.stating("every alternative of an arm binds the same names");
            }
            Error::BindingNamesItself {
                name,
                another,
                function,
            } => {
                f.text("binding names itself");
                f.stating(format_args!(
                    "`{name}` is written in what it is bound to, and a `let` in a block is named only by what follows it"
                ));
                if *another {
                    f.stating(format_args!(
                        "another `{name}` is in scope: give this one a name of its own to read it"
                    ));
                }
                if *function {
                    f.stating(format_args!(
                        "a function that calls itself is a declaration, written `def {name}` outside every other and above a program's final term: give it what it reads of this block as parameters, facts included"
                    ));
                }
                if !another && !function {
                    f.stating(format_args!("nothing else in scope is named `{name}`"));
                }
            }
            Error::GuardHoldsAction => {
                f.text("action in a guard");
                f.stating("a guard decides which arm is taken and holds no `!`");
                f.stating(
                    "bind the action inside the arm that tests it, `| p => let held = action!; match | held => … | _ => … end`",
                );
            }
            Error::ModuleLoadFailed { module, cause } => {
                let Report {
                    headline, facts, ..
                } = cause.report();
                f.text(headline);
                facts.into_iter().for_each(|fact| f.stating(fact));
                match (&**cause, read_as(module)) {
                    (LoadError::Read { path, .. }, Some(_)) => f.stating(format_args!(
                        "`{}` is read from {}",
                        module.join(),
                        path.display()
                    )),
                    (_, Some(fact)) => f.stating(fact),
                    (_, None) => {}
                }
            }
            Error::SharedDirectory {
                module,
                keeper,
                directory,
            } => {
                let named = |module: &Qualifier| match module.is_root() {
                    true => "the unit's root".to_string(),
                    false => format!("`{}`", module.join()),
                };
                f.text("shared directory");
                f.stating(format_args!(
                    "{} and {} keep their modules in {}",
                    named(keeper),
                    named(module),
                    directory.display()
                ));
                f.stating("a directory holds the modules of one");
                f.stating(format_args!(
                    "give {} a directory of its own",
                    named(module)
                ));
            }
            Error::Located { error, .. } => error.say(f),
        }
    }
}

/// The fact that says which module a file was read as, beneath the report of a file that could not be read or parsed. None at the compilation root, where the file is the subject itself and is read as no module of another.
fn read_as(module: &Qualifier) -> Option<String> {
    (!module.is_root()).then(|| format!("read as the module `{}`", module.join()))
}

/// Why a `.crs` file could not become a parsed module or program: unreadable, or read but failed to parse. Returned directly by [`open_entrypoint`](crate::open_entrypoint) and [`read_module`](crate::read_module); for a `mod`-declared file it is wrapped in [`Error::ModuleLoadFailed`], which adds which module was being loaded.
#[derive(Debug)]
pub enum LoadError {
    Read {
        path: PathBuf,
        error: io::Error,
    },
    /// The file `package`'s manifest says one of its executables is compiled from, where nothing stands.
    Executable {
        path: PathBuf,
        error: io::Error,
        package: String,
    },
    Parse(ParserError),
    /// A program's text that was not read as one, by each failure that kept it from being one.
    Program(Unread),
}

impl LoadError {
    /// The failure as data: the io error, about the file that could not be read, or the parser's own report at the offset it stopped.
    pub fn report(&self) -> Report {
        match self {
            LoadError::Read { path, error } => {
                let mut said = Said::line("unreadable file");
                said.stating(OsError(error));

                Report::about(About::Path(path.clone()), said)
            }
            LoadError::Executable {
                path,
                error,
                package,
            } => {
                let mut said = Said::line("unreadable file");
                said.stating(OsError(error));
                said.stating(format_args!(
                    "an executable of `{package}` is compiled from this file"
                ));
                said.stating("its row in `[executables]` may state another `path`");

                Report::about(About::Path(path.clone()), said)
            }
            LoadError::Parse(error) => error.report(),
            LoadError::Program(unread) => unread.first().report(),
        }
    }

    /// Every report of the failure: [`report`](Self::report)'s alone, but for a program's text its broken items left with no final term, which reports each of them.
    pub fn reports(&self) -> Vec<Report> {
        match self {
            LoadError::Program(unread) => unread.reports(),
            LoadError::Read { .. } | LoadError::Executable { .. } | LoadError::Parse(_) => {
                vec![self.report()]
            }
        }
    }
}

/// What a unit that did not lower is refused with: the lowering's own refusal, and the report of each item the parser could not read, in the order they are written. A reader fixing an item is owed the refusal in the same run, and one fixing the refusal the items, as a unit that lowers hands them on ([`PreparedText::broken`](crate::PreparedText::broken)).
#[derive(Debug)]
pub struct Unlowered {
    pub broken: Vec<Report>,
    pub error: Error,
}

impl Unlowered {
    /// Every report of the refusal: each item the parser could not read, then the lowering's own.
    pub fn reports(&self) -> Vec<Report> {
        self.broken
            .iter()
            .cloned()
            .chain([self.error.report()])
            .collect()
    }

    /// Renders the refusal for the user: each of its [`reports`](Self::reports) as a block, a blank line between.
    pub fn format(&self) -> String {
        self.reports()
            .iter()
            .map(Report::render)
            .collect::<Vec<_>>()
            .join("\n\n")
    }
}
