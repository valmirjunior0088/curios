use {
    super::{BegunPayload, EmissionBlockName, EmissionValueName},
    std::collections::{HashMap, HashSet},
};

#[derive(Debug, Clone)]
pub struct LocalData {
    pub local_name: curios_wasm::LocalName,
}

impl LocalData {
    pub fn new(local_name: curios_wasm::LocalName) -> Self {
        Self { local_name }
    }
}

/// How entering a block branches to its body. A region with multiple blocks (or a single block with a back-edge) trampolines through a `loop`: `enter` sets the dispatcher index and branches to the loop, whose `br_table` then selects the block. A single block with no back-edge instead branches straight out of its own label — a plain forward `br` — so it needs neither index nor loop.
#[derive(Debug, Clone)]
pub enum Dispatch {
    Loop {
        dispatch_label: curios_wasm::LabelName,
        index_local: curios_wasm::LocalName,
        index: usize,
    },
    NaturalLoop {
        loop_label: curios_wasm::LabelName,
    },
    /// Entering a localized dispatcher from *outside* the irreducible component: set the target member's index, then branch to the enter block that falls into the dispatch loop. Cross-edges *inside* the component use the [`Dispatch::Loop`] registration instead, branching to the loop directly.
    Enter {
        enter_label: curios_wasm::LabelName,
        index_local: curios_wasm::LocalName,
        index: usize,
    },
    Direct,
}

#[derive(Debug, Clone)]
pub struct BlockData<'a> {
    pub dispatch: Dispatch,
    pub label_name: curios_wasm::LabelName,
    pub params: Vec<(&'a EmissionValueName, LocalData)>,
}

impl<'a> BlockData<'a> {
    pub fn new(
        dispatch_label: curios_wasm::LabelName,
        index_local: curios_wasm::LocalName,
        index: usize,
        block_name: &'a EmissionBlockName,
        params: Vec<(&'a EmissionValueName, LocalData)>,
    ) -> Self {
        Self {
            dispatch: Dispatch::Loop {
                dispatch_label,
                index_local,
                index,
            },
            label_name: curios_wasm::LabelName::from(format!("${}", block_name)),
            params,
        }
    }

    /// A single-target block reached only by forward branches — no dispatcher, no loop. `enter` branches straight out of `label_name` into the body.
    pub fn new_direct(
        block_name: &'a EmissionBlockName,
        params: Vec<(&'a EmissionValueName, LocalData)>,
    ) -> Self {
        Self {
            dispatch: Dispatch::Direct,
            label_name: curios_wasm::LabelName::from(format!("${}", block_name)),
            params,
        }
    }

    /// A loop header referenced from *inside* its own loop: back edges branch to `loop_label`, which is distinct from the header's forward-entry block label so the two never collide. The enclosing scope registers the same block under [`BlockData::new_direct`] for forward entry.
    pub fn new_loop(
        loop_label: curios_wasm::LabelName,
        params: Vec<(&'a EmissionValueName, LocalData)>,
    ) -> Self {
        Self {
            dispatch: Dispatch::NaturalLoop {
                loop_label: loop_label.clone(),
            },
            label_name: loop_label,
            params,
        }
    }

    /// A member of an irreducible component referenced from *outside* it: branch in through the dispatcher's enter block, having set this member's index.
    pub fn new_dispatch_enter(
        enter_label: curios_wasm::LabelName,
        index_local: curios_wasm::LocalName,
        index: usize,
        block_name: &'a EmissionBlockName,
        params: Vec<(&'a EmissionValueName, LocalData)>,
    ) -> Self {
        Self {
            dispatch: Dispatch::Enter {
                enter_label,
                index_local,
                index,
            },
            label_name: curios_wasm::LabelName::from(format!("${}", block_name)),
            params,
        }
    }

    /// Whether this is a natural loop's header as its own body sees it, entered by going back to the loop's start: a frame registering one is the scope of that body, and its preheader runs once each time the loop is entered from outside.
    pub fn is_loop_header(&self) -> bool {
        matches!(self.dispatch, Dispatch::NaturalLoop { .. })
    }

    /// The values this block binds on entry, in the order a branch pushes them. A branch reads them to load each argument the way the parameter it feeds is held.
    pub fn params(&self) -> &[(&'a EmissionValueName, LocalData)] {
        &self.params
    }

    pub fn bind(&self, arity: usize) -> Vec<curios_wasm::Instr> {
        assert_eq!(
            self.params.len(),
            arity,
            "block `{}` expects {} params, got {}",
            self.label_name,
            self.params.len(),
            arity,
        );

        self.params
            .iter()
            .rev()
            .map(|(_, local_data)| curios_wasm::Instr::LocalSet {
                local_name: local_data.local_name.clone(),
            })
            .collect()
    }

    pub fn enter(&self, arity: usize) -> Vec<curios_wasm::Instr> {
        let bind = self.bind(arity);

        let branch = match &self.dispatch {
            Dispatch::Loop {
                dispatch_label,
                index_local,
                index,
            } => vec![
                curios_wasm::Instr::I32Const {
                    value: *index as i32,
                },
                curios_wasm::Instr::LocalSet {
                    local_name: index_local.clone(),
                },
                curios_wasm::Instr::Br {
                    label_name: dispatch_label.clone(),
                },
            ],
            Dispatch::NaturalLoop { loop_label } => vec![curios_wasm::Instr::Br {
                label_name: loop_label.clone(),
            }],
            Dispatch::Enter {
                enter_label,
                index_local,
                index,
            } => vec![
                curios_wasm::Instr::I32Const {
                    value: *index as i32,
                },
                curios_wasm::Instr::LocalSet {
                    local_name: index_local.clone(),
                },
                curios_wasm::Instr::Br {
                    label_name: enter_label.clone(),
                },
            ],
            Dispatch::Direct => vec![curios_wasm::Instr::Br {
                label_name: self.label_name.clone(),
            }],
        };

        bind.into_iter().chain(branch).collect()
    }
}

#[derive(Debug)]
pub struct Frame<'a> {
    pub params: HashMap<&'a EmissionValueName, LocalData>,
    pub values: HashMap<&'a EmissionValueName, curios_wasm::LocalName>,
    /// The region's `Tuple`, `List` and `Row` constructions, so a load of one at a raw carrier is a build failure rather than a `ref.cast` trap. See [`Context::refuse_raw_aggregate`](super::Context::refuse_raw_aggregate).
    pub aggregates: HashSet<&'a EmissionValueName>,
    pub blocks: Vec<(&'a EmissionBlockName, BlockData<'a>)>,
    pub instrs: Vec<curios_wasm::Instr>,
    /// The array of each literal of the region begun and not finished, with what it holds by now ([`Context::bound_element_instrs`](super::Context::bound_element_instrs)).
    pub payloads: HashMap<&'a EmissionValueName, BegunPayload>,
    /// What a natural loop's frame runs before the loop each time it is entered from outside, and never on a back edge: the reset of what a read inside it keeps from one turn to the next.
    pub preheader: Vec<curios_wasm::Instr>,
}

impl<'a> Frame<'a> {
    pub fn new(
        params: HashMap<&'a EmissionValueName, LocalData>,
        aggregates: HashSet<&'a EmissionValueName>,
        blocks: Vec<(&'a EmissionBlockName, BlockData<'a>)>,
    ) -> Self {
        Self {
            params,
            values: HashMap::new(),
            aggregates,
            blocks,
            instrs: Default::default(),
            payloads: HashMap::new(),
            preheader: Vec::new(),
        }
    }

    /// A frame that binds nothing of its own — the `loop` and localized-dispatcher scopes, which exist to register block labels.
    pub fn structural(blocks: Vec<(&'a EmissionBlockName, BlockData<'a>)>) -> Self {
        Self::new(HashMap::new(), HashSet::new(), blocks)
    }
}
