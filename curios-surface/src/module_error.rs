use {
    crate::Unread,
    curios_common::{About, Code, OsError, Qualifier, Report, Said},
    curios_parse::ParserError,
    std::{fmt, io, path::PathBuf},
};

/// What can go wrong where a unit's modules are found and read ([`RootSource`](crate::RootSource)). It stands at no place in a text: the `mod` line that asked for the module is known to whoever read the line.
#[derive(Debug)]
pub enum ModuleError {
    /// No module stands at the path.
    NotFound { path: String },
    /// The module's file could not be read, or did not parse.
    NotLoaded {
        module: Qualifier,
        cause: Box<LoadError>,
    },
    /// Two modules of a unit keep their own modules in one directory, as two do whose directories are links to one. Refused where `module` reads from it, `keeper` having read from it first.
    SharedDirectory {
        module: Qualifier,
        keeper: Qualifier,
        directory: PathBuf,
    },
}

impl ModuleError {
    /// The nested parser's report, in the module's own file, with the fact of which module the file was read as where it is not the root's own, when this is a module that failed to parse.
    pub fn parse_failure(&self) -> Option<Report> {
        let Self::NotLoaded { module, cause } = self else {
            return None;
        };
        let LoadError::Parse(error) = &**cause else {
            return None;
        };
        let mut report = error.report();
        report.facts.extend(read_as(module));

        Some(report)
    }

    /// The error as data: what it says, about no place of its own, except a module that failed to parse, whose report is the parser's own ([`ModuleError::parse_failure`]).
    pub fn report(&self) -> Report {
        self.parse_failure()
            .unwrap_or_else(|| Report::of(None, self.said()))
    }

    /// Renders the error for the user: its [`report`](Self::report) as a block.
    pub fn format(&self) -> String {
        self.report().render()
    }

    /// What the error says: its sentence, and each fact beneath it.
    pub fn said(&self) -> Said {
        let mut said = Said::default();
        self.say(&mut said);

        said
    }

    /// Say the error onto `f`.
    pub fn say(&self, f: &mut Said) {
        match self {
            ModuleError::NotFound { path } => {
                f.text("unknown module");
                f.stating(format_args!("not found: {}", Code(path)));
            }
            ModuleError::NotLoaded { module, cause } => {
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
            ModuleError::SharedDirectory {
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
        }
    }
}

impl fmt::Display for ModuleError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.said().fmt(formatter)
    }
}

/// The fact that says which module a file was read as, beneath the report of a file that could not be read or parsed. None at the compilation root, where the file is the subject itself and is read as no module of another.
fn read_as(module: &Qualifier) -> Option<String> {
    (!module.is_root()).then(|| format!("read as the module `{}`", module.join()))
}

/// Why a `.crs` file could not become a parsed module or program: unreadable, or read but failed to parse. Returned directly by [`open_entrypoint`](crate::open_entrypoint) and [`read_module`](crate::read_module); for a `mod`-declared file it is wrapped in [`ModuleError::NotLoaded`], which adds which module was being loaded.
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
