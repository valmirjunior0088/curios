//! What a top-level item declares, apart from what it says.
//!
//! Everything a lowering decides before it lowers a declaration is read off heads: which names a module binds and which it exports, which modules it declares and where each is written, what each `use` brings into scope, and where each declaration's own text lies. Only a declaration's lowering reads its tree, so the passes over a whole unit take heads and never an item.
//!
//! **A file's heads are a function of its text.** A unit keeps each of its files' heads with the text they were read from ([`Scan`]), and a later lowering of the same sources that reads a file as that text takes them: the file is parsed only where one of its declarations is lowered again.

use {
    curios_common::{Report, Source, SourceName, Span, recurse},
    curios_surface::{Label, Module, TopItem, TopUse},
    std::{mem, ops::Deref, path::PathBuf, rc::Rc, sync::Arc},
};

/// A name an item declares, and whether it is `pub`.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Labelled {
    pub label: Label,
    pub vis_pub: bool,
}

/// An `induct`: its name, whether the name and the representation are `pub`, and its constructors' names.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Family {
    pub label: Label,
    pub vis_pub: bool,
    pub rep_pub: bool,
    pub cases: Vec<Label>,
}

/// A `struct`: its name, and whether the name and the representation are `pub`.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Nominal {
    pub label: Label,
    pub vis_pub: bool,
    pub rep_pub: bool,
}

/// A `concept`: its name, whether it is `pub`, and its methods' names. A superclass edge has none.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Interface {
    pub label: Label,
    pub vis_pub: bool,
    pub fields: Vec<Label>,
}

/// What one top-level item declares: one variant for each kind of item, holding what the passes over a unit read of it.
///
/// A `mod` written inline holds its items' heads, so the type reaches itself and its archived bounds are the ones a recursive type states.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub enum Head {
    /// A `mod`: its name, whether it is `pub`, where the whole declaration is written, and its items' heads where its body is written inline. A file-backed module's are its file's.
    Mod {
        label: Label,
        vis_pub: bool,
        span: Option<Span>,
        #[archived_recursive]
        inline: Option<InlineHeads>,
    },
    /// A `use`, whole: it is the scope the declarations after it are lowered in.
    Use(TopUse),
    Let(Labelled),
    Induct(Family),
    Struct(Nominal),
    Concept(Interface),
    /// A `satisfy`, which declares no name.
    Witness,
    Foreign(Labelled),
    Test(Label),
    /// An item the parser could not read: the name its head declared, where it got that far, and the parser's report.
    Broken {
        declares: Option<Label>,
        /// What it may have declared that nothing says.
        lost: curios_surface::Lost,
        report: Report,
    },
}

/// One item's head, and where the item's own text lies in its file. `None` for an item that was built rather than written.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Headed {
    pub head: Head,
    pub own: Option<Span>,
}

/// The heads of the items a module written inline holds. A module is written in a module as deep as its program nests them, so their copy, their release and their placing each pass here at each level and take their room inside [`recurse`].
#[derive(Debug)]
#[curios_archive::archived]
pub struct InlineHeads(Vec<Headed>);

impl InlineHeads {
    fn rebase(&mut self, source: &Arc<Source>) {
        recurse(|| {
            for headed in &mut self.0 {
                headed.rebase(source);
            }
        });
    }
}

impl From<Vec<Headed>> for InlineHeads {
    fn from(heads: Vec<Headed>) -> Self {
        Self(heads)
    }
}

impl Deref for InlineHeads {
    type Target = [Headed];

    fn deref(&self) -> &[Headed] {
        &self.0
    }
}

impl Clone for InlineHeads {
    fn clone(&self) -> Self {
        recurse(|| Self(self.0.clone()))
    }
}

/// The heads are taken out and freed inside the bracket, none left in their place.
impl Drop for InlineHeads {
    fn drop(&mut self) {
        let heads = mem::take(&mut self.0);
        recurse(|| drop(heads));
    }
}

/// What one file of a unit declared: its items' heads, in the text they were read from. A later lowering that reads the same text takes these and does not parse the file.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Scan {
    pub source: Arc<Source>,
    pub heads: Rc<Vec<Headed>>,
}

impl Scan {
    /// This scan, restored, lying in a source given the file `file_of` resolves its name to, where it resolves: a source is stored by its name alone, so a scan restored for a unit whose package stands on the machine names the file its text was read from, as the unit's anchors do. Its heads are placed in that source, which holds the text they were read from.
    pub(super) fn filed(self, file_of: &dyn Fn(&SourceName) -> Option<PathBuf>) -> Self {
        let Some(name) = self.source.name() else {
            return self;
        };
        let Some(file) = file_of(name) else {
            return self;
        };
        let source = Arc::new(Source::of(
            Some(name.clone()),
            Some(file),
            self.source.text(),
        ));
        let heads = self
            .heads
            .iter()
            .map(|headed| headed.rebased(&source))
            .collect();

        Self {
            source,
            heads: Rc::new(heads),
        }
    }
}

impl Headed {
    /// The heads of `module`'s items, in the items' order.
    pub(super) fn of(module: &Module) -> Vec<Headed> {
        module
            .items
            .iter()
            .enumerate()
            .map(|(index, item)| Headed {
                head: Head::of(item),
                own: module.spans.get(index).cloned(),
            })
            .collect()
    }

    /// This head placed in `source`, which holds the text it was read from. A scan restored from a cabinet lies in a source of its own, and its file is read again as another holding the same text.
    pub(super) fn rebased(&self, source: &Arc<Source>) -> Headed {
        let mut placed = self.clone();
        placed.rebase(source);
        placed
    }

    fn rebase(&mut self, source: &Arc<Source>) {
        if let Some(own) = &mut self.own {
            own.source = Arc::clone(source);
        }
        match &mut self.head {
            Head::Mod {
                label,
                span,
                inline,
                ..
            } => {
                label.rebase(source);
                if let Some(span) = span {
                    span.source = Arc::clone(source);
                }
                if let Some(heads) = inline {
                    heads.rebase(source);
                }
            }
            Head::Use(use_item) => use_item.rebase(source),
            Head::Let(let_) => let_.label.rebase(source),
            Head::Induct(family) => {
                family.label.rebase(source);
                family.cases.iter_mut().for_each(|case| case.rebase(source));
            }
            Head::Struct(nominal) => nominal.label.rebase(source),
            Head::Concept(interface) => {
                interface.label.rebase(source);
                interface
                    .fields
                    .iter_mut()
                    .for_each(|field| field.rebase(source));
            }
            Head::Witness => {}
            Head::Foreign(foreign) => foreign.label.rebase(source),
            Head::Test(label) => label.rebase(source),
            Head::Broken {
                declares, report, ..
            } => {
                if let Some(label) = declares {
                    label.rebase(source);
                }
                if let Some(span) = report.span_mut() {
                    span.source = Arc::clone(source);
                }
                for note in &mut report.notes {
                    note.span.source = Arc::clone(source);
                }
            }
        }
    }
}

impl Head {
    /// The name this item opens a namespace under, where it opens one, beside the keyword it is written with: a module's, a family's, whose constructors stand under it, and a concept's, whose methods do. A family or a concept the parser could not read opens its own, by which keyword is not known.
    pub(super) fn opens(&self) -> Option<(&'static str, &Label)> {
        match self {
            Head::Mod { label, .. } => Some(("mod ", label)),
            Head::Induct(family) => Some(("induct ", &family.label)),
            Head::Concept(interface) => Some(("concept ", &interface.label)),
            Head::Broken {
                declares: Some(label),
                lost,
                ..
            } if lost.members => Some(("", label)),
            Head::Use(_)
            | Head::Let(_)
            | Head::Struct(_)
            | Head::Witness
            | Head::Foreign(_)
            | Head::Test(_)
            | Head::Broken { .. } => None,
        }
    }

    fn of(item: &TopItem) -> Self {
        match item {
            TopItem::Mod(declaration) => Head::Mod {
                label: declaration.label.clone(),
                vis_pub: declaration.vis_pub,
                span: declaration.span.clone(),
                // With room to recurse: a module is written in a module as deep as its program nests them.
                inline: declaration
                    .module
                    .as_ref()
                    .map(|module| recurse(|| Headed::of(module)).into()),
            },
            TopItem::Use(use_item) => Head::Use(use_item.clone()),
            TopItem::Let(let_) => Head::Let(Labelled {
                label: let_.label.clone(),
                vis_pub: let_.vis_pub,
            }),
            TopItem::Induct(induct) => Head::Induct(Family {
                label: induct.label.clone(),
                vis_pub: induct.vis_pub,
                rep_pub: induct.rep_pub,
                cases: induct.cases.iter().map(|case| case.label.clone()).collect(),
            }),
            TopItem::Struct(struct_) => Head::Struct(Nominal {
                label: struct_.label.clone(),
                vis_pub: struct_.vis_pub,
                rep_pub: struct_.rep_pub,
            }),
            TopItem::Concept(concept) => Head::Concept(Interface {
                label: concept.label.clone(),
                vis_pub: concept.vis_pub,
                fields: concept
                    .fields
                    .iter()
                    .filter_map(|field| field.label().cloned())
                    .collect(),
            }),
            TopItem::Witness(_) => Head::Witness,
            TopItem::Foreign(foreign) => Head::Foreign(Labelled {
                label: foreign.label.clone(),
                vis_pub: foreign.vis_pub,
            }),
            TopItem::Test(test) => Head::Test(test.label.clone()),
            TopItem::Broken(broken) => Head::Broken {
                declares: broken.declares.clone(),
                lost: broken.lost,
                report: broken.error.report(),
            },
        }
    }
}
