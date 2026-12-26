//! How each declaration a compilation judges is judged: one value, handed by every entry point of the pipeline from the invocation down to each checker, so a setting of the judgment is added in one place and reaches every path a compilation takes.

use {
    curios_common::SyntaxRegistry,
    curios_core::{DEFAULT_BUDGET, Global, Hearing},
    curios_elab::SpelledHearing,
    curios_surface::Spelling,
    curios_unit::helpers_here,
    std::{
        rc::Rc,
        sync::{
            Arc,
            atomic::{AtomicBool, AtomicU64, Ordering},
        },
    },
};

/// How each declaration is judged, whichever checker judges it and whichever entry point compiles it.
#[derive(Debug, Clone)]
pub struct Judging {
    /// Units of reduction work each declaration may spend in either checker, restored at every declaration ([`DEFAULT_BUDGET`] states why a budget counts work rather than time).
    pub budget: u64,
    /// The declaration whose judgments are written into the run's recording, where one is asked ([`Judgments`]).
    pub judgments: Option<Judgments>,
    /// How many threads may finish a unit's declarations ahead of the walk over them (`curios_unit::elaborating_with_helpers`): the product's to say, and no part of what any declaration is judged to be.
    pub helpers: usize,
}

impl Judging {
    /// This judging with as many helpers as the machine has room for ([`helpers_here`]): what a product that runs on one asks for.
    pub fn with_helpers(self) -> Self {
        Self {
            helpers: helpers_here(),
            ..self
        }
    }

    /// How many helpers a whole compile of a unit may start. None where a declaration's judgments are written, which the walk alone writes.
    pub fn helping(&self) -> usize {
        match self.judgments {
            Some(_) => 0,
            None => self.helpers,
        }
    }

    /// The hearing the certifier is handed, where a declaration's judgments are asked for: its questions written in Curios/Core, as `syntax` spells it.
    pub fn hearing(&self, syntax: &SyntaxRegistry) -> Option<Rc<Hearing>> {
        self.spelled_hearing(syntax).map(|spelled| spelled.hearing)
    }

    /// The hearing the elaborator is handed: [`Judging::hearing`], beside the spelling its notation is, which writes the lowered terms the elaborator is handed as the hearing writes Core.
    pub fn spelled_hearing(&self, syntax: &SyntaxRegistry) -> Option<SpelledHearing> {
        self.judgments.as_ref().map(|judgments| {
            let spelling = Rc::new(Spelling::core_text(syntax));
            SpelledHearing {
                hearing: Rc::new(Hearing::new(
                    judgments.asked,
                    spelling.clone(),
                    Arc::clone(&judgments.heard),
                    Arc::clone(&judgments.numbered),
                )),
                spelling,
            }
        })
    }
}

impl Default for Judging {
    /// The default budget, [`DEFAULT_BUDGET`], no judgment written, and no helper.
    fn default() -> Self {
        Self {
            budget: DEFAULT_BUDGET,
            judgments: None,
            helpers: 0,
        }
    }
}

/// The one declaration whose judgments a run writes, and whether a checker judged it.
///
/// **Judged again, whatever a cache holds of it.** A declaration taken from a cache is judged by no checker, so a fold asked for one reads no cache at all ([`Fold::new`](crate::Fold::new)): which unit declares it is known only once the unit is read, and a unit read whole is judged whole.
///
/// **A clone marks the one flag and counts on the one count**, so the value handed down to every compilation of a run answers, once the run is over, whether any of them judged the declaration, and each judgment any of them writes is numbered once in the run.
#[derive(Debug, Clone)]
pub struct Judgments {
    asked: Global,
    heard: Arc<AtomicBool>,
    numbered: Arc<AtomicU64>,
}

impl Judgments {
    /// The judgments of `asked`, which no checker has judged yet.
    pub fn new(asked: Global) -> Self {
        Self {
            asked,
            heard: Arc::default(),
            numbered: Arc::default(),
        }
    }

    /// The declaration asked.
    pub fn asked(&self) -> Global {
        self.asked
    }

    /// Whether a checker judged an item declaring the declaration asked.
    pub fn heard(&self) -> bool {
        self.heard.load(Ordering::Relaxed)
    }
}
