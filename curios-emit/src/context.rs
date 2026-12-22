mod coordination;

use {
    super::{
        BigHelper, BlockData, ClsrData, EmissionArg, EmissionBlockName, EmissionCallTarget,
        EmissionCode, EmissionData, EmissionFunctionName, EmissionHostTarget, EmissionJumpTarget,
        EmissionMatchTarget, EmissionTail, EmissionValue, EmissionValueName, FieldData, Frame,
        FuncData, ImmediateLayout, LocalData, Position, ScalarLeaf, Table, concrete_val, get,
        i32_const, set,
    },
    curios_abi::{ForeignFunction, WireLeaf, WireReference, WireShape, WireType},
    curios_common::Entropy,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap},
        iter,
        sync::Arc,
    },
};

/// `val_type` with null admitted, so a local of it has a default to start at: a non-nullable reference has none, and a scalar is already defaultable.
fn nullable(val_type: curios_wasm::ValType) -> curios_wasm::ValType {
    match val_type {
        curios_wasm::ValType::Ref(ref_type) => curios_wasm::ValType::Ref(curios_wasm::RefType {
            is_nullable: true,
            ..ref_type
        }),
        scalar => scalar,
    }
}

/// The passive data segment every constant's bytes are laid in, the module's refusals having each its own.
pub fn constants_data_name() -> curios_wasm::DataName {
    curios_wasm::DataName::from("constants")
}

fn is_sequential_from_zero(cases: &BTreeMap<u32, EmissionJumpTarget>) -> bool {
    cases.keys().enumerate().all(|(i, &k)| k == i as u32)
}

/// A place in a literal, or its length, as the module writes it.
fn word(count: usize) -> i32 {
    i32::try_from(count).expect("a literal's length is a word")
}

/// What a literal stores in an array of its own: the array's type, the elements in order, and what each is loaded as.
#[derive(Debug)]
pub struct LiteralPayload<'a> {
    array: curios_wasm::TypeName,
    elems: &'a [EmissionValueName],
    load: LoadAs,
}

impl<'a> LiteralPayload<'a> {
    pub fn list(table: &Table<'_>, elems: &'a [EmissionValueName]) -> Self {
        Self {
            array: table.list_rope().payload,
            elems,
            load: LoadAs::Null,
        }
    }

    pub fn chunk(table: &Table<'_>, elems: &'a [EmissionValueName]) -> Self {
        Self {
            array: table.bytes_rope().payload,
            elems,
            load: LoadAs::Nat,
        }
    }

    /// The payload of `value`, `None` where it is no literal or one an immediate holds.
    pub fn of(table: &Table<'_>, value: &'a EmissionValue) -> Option<Self> {
        match value {
            EmissionValue::Pure(EmissionData::List(elems)) => Some(Self::list(table, elems)),
            EmissionValue::Eval(EmissionCode::Intrinsic(
                curios_cps::Intrinsic::BytesChunk(arity),
                args,
            )) if !ImmediateLayout::new().holds(*arity) => Some(Self::chunk(table, args)),
            _ => None,
        }
    }

    pub fn elems(&self) -> &'a [EmissionValueName] {
        self.elems
    }
}

/// A literal's array, made and not yet the literal's: the local holding it, and the places in it stored by now.
#[derive(Debug)]
pub struct BegunPayload {
    array: curios_wasm::LocalName,
    stored: BTreeSet<usize>,
}

#[derive(Debug)]
pub enum Context<'a, 'b> {
    /// A constant, which the start function builds: its locals are that function's, every constant's alike, and `bytes` the ones every constant reads its own from.
    Const {
        table: &'a Table<'a>,
        locals: &'b mut Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
        bytes: &'b mut Vec<u8>,
    },
    Closure {
        table: &'a Table<'a>,
        data: &'a ClsrData<'a>,
        entropy: Entropy,
        locals: &'b mut Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
        frames: Vec<Frame<'a>>,
    },
    Function {
        table: &'a Table<'a>,
        data: &'a FuncData<'a>,
        entropy: Entropy,
        locals: &'b mut Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
        frames: Vec<Frame<'a>>,
    },
}

impl<'a, 'b> Context<'a, 'b> {
    pub fn new_const(
        table: &'a Table<'a>,
        locals: &'b mut Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
        bytes: &'b mut Vec<u8>,
    ) -> Self {
        Self::Const {
            table,
            locals,
            bytes,
        }
    }

    pub fn new_clsr(
        table: &'a Table<'a>,
        data: &'a ClsrData<'a>,
        locals: &'b mut Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
    ) -> Self {
        Self::Closure {
            table,
            data,
            entropy: Entropy::new(),
            locals,
            frames: Vec::new(),
        }
    }

    pub fn new_func(
        table: &'a Table<'a>,
        data: &'a FuncData<'a>,
        locals: &'b mut Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
    ) -> Self {
        Self::Function {
            table,
            data,
            entropy: Entropy::new(),
            locals,
            frames: Vec::new(),
        }
    }

    pub fn table(&self) -> &'a Table<'a> {
        match self {
            Self::Const { table, .. }
            | Self::Closure { table, .. }
            | Self::Function { table, .. } => table,
        }
    }

    pub fn find_field(&self, value_name: &EmissionValueName) -> Option<FieldData> {
        match self {
            Self::Const { .. } | Self::Function { .. } => None,
            Self::Closure { data, .. } => data.find_field(value_name),
        }
    }

    pub fn params(&self) -> HashMap<&'a EmissionValueName, LocalData> {
        match self {
            Self::Const { .. } => panic!("`Context` lacks params"),
            // A parameter arrives through a nullable signature, so a read of it asserts what it needs exactly as a read of a field or a block parameter does.
            Self::Closure { data, .. } => data
                .params()
                .into_iter()
                .map(|(value_name, local_name)| (value_name, LocalData::new(local_name)))
                .collect(),
            Self::Function { data, .. } => data
                .params()
                .into_iter()
                .map(|(value_name, local_name)| (value_name, LocalData::new(local_name)))
                .collect(),
        }
    }

    pub fn is_resume(&self, block_name: &EmissionBlockName) -> bool {
        match self {
            Self::Const { .. } => false,
            Self::Closure { data, .. } => data.is_resume(block_name),
            Self::Function { data, .. } => data.is_resume(block_name),
        }
    }

    /// What this body hands back, each value at its position: a function's as its signature states, and a closure's the one reference its arity's uniform type returns.
    fn own_results(&self) -> Vec<Position> {
        match self {
            Self::Const { .. } => panic!("`Context` lacks a return"),
            Self::Closure { .. } => vec![Position::Reference],
            Self::Function { data, .. } => data.signature().results.clone(),
        }
    }

    pub fn push_local(
        &mut self,
        string: &str,
        val_type: curios_wasm::ValType,
    ) -> curios_wasm::LocalName {
        match self {
            Self::Const { locals, .. } => {
                let local_name = curios_wasm::LocalName::from(format!("{}${string}", locals.len()));
                locals.push((local_name.clone(), val_type));

                local_name
            }
            Self::Closure {
                entropy, locals, ..
            }
            | Self::Function {
                entropy, locals, ..
            } => {
                let entropy = entropy.fresh();
                let local_name = if string.is_empty() {
                    curios_wasm::LocalName::from(format!("{entropy}"))
                } else {
                    curios_wasm::LocalName::from(format!("{entropy}${string}"))
                };

                locals.push((local_name.clone(), val_type));

                local_name
            }
        }
    }

    /// An array of `length` elements read from `constant`, a constant's bytes, which are laid after every other's in the one segment they share: a program writes as many constants as it likes, and engines bound how many segments a module has.
    pub fn constant_instrs(
        &mut self,
        array: curios_wasm::TypeName,
        constant: &[u8],
        length: i32,
    ) -> [curios_wasm::Instr; 3] {
        let Self::Const { bytes, .. } = self else {
            panic!("a constant's bytes are read by the start function alone");
        };
        let offset =
            i32::try_from(bytes.len()).expect("the constants' bytes are counted in a word");
        bytes.extend_from_slice(constant);

        [
            i32_const(offset),
            i32_const(length),
            curios_wasm::Instr::ArrayNewData {
                type_name: array,
                data_name: constants_data_name(),
            },
        ]
    }

    /// The payload of `literal`, or of a constant where that is `None`: made at its length, then stored an element at a time. A literal is as long as its author wrote it, and an instruction taking all of it at once holds every element on the stack, which each engine bounds and which Binaryen's passes pay for.
    ///
    /// What the array holds by now, where it was begun, is what the region bound since ([`Context::bound_element_instrs`]); what is stored here is every other element: one bound before the array was begun or outside the region, or a constant.
    pub fn payload_instrs(
        &mut self,
        literal: Option<&EmissionValueName>,
        payload: &LiteralPayload<'a>,
    ) -> Vec<curios_wasm::Instr> {
        let begun = literal.and_then(|literal| self.this_frame()?.payloads.remove(literal));
        let mut instrs = Vec::new();
        let begun = begun.unwrap_or_else(|| self.begin_payload(payload, &mut instrs));
        for index in 0..payload.elems.len() {
            if !begun.stored.contains(&index) {
                instrs.extend(self.element_instrs(payload, &begun.array, index));
            }
        }
        instrs.push(get(&begun.array));

        instrs
    }

    /// Store the element at `index` of `literal`, which the region has just bound, where the literal's array is begun, and begin it where `is_alone` says that no other literal of the region holds the element. Held until the literal stands, each element would have a local of its own, and a long literal more than an engine takes; stored here, it needs one until this read. Nothing sees the array before the literal does, and a region's bindings are pure, so none of them can tell.
    ///
    /// **An element two or more literals hold begins none of their arrays**, which would all be live from there, one for each, where the element is one local. So an array is live only while the element that began it would have been, and what still waits for its literal is such an element, bound before the literal's array is begun.
    pub fn bound_element_instrs(
        &mut self,
        literal: &'a EmissionValueName,
        payload: &LiteralPayload<'a>,
        index: usize,
        is_alone: bool,
    ) -> Vec<curios_wasm::Instr> {
        let mut instrs = Vec::new();
        let begun = self
            .this_frame()
            .and_then(|frame| frame.payloads.remove(literal));
        let mut begun = match begun {
            Some(begun) => begun,
            None if is_alone => self.begin_payload(payload, &mut instrs),
            None => return instrs,
        };
        instrs.extend(self.element_instrs(payload, &begun.array, index));
        begun.stored.insert(index);
        self.this_frame()
            .expect("a region binds its elements in its frame")
            .payloads
            .insert(literal, begun);

        instrs
    }

    /// Make `payload`'s array, at its length and holding nothing yet, in a local of its own.
    fn begin_payload(
        &mut self,
        payload: &LiteralPayload<'a>,
        instrs: &mut Vec<curios_wasm::Instr>,
    ) -> BegunPayload {
        let array = self.push_local("payload", concrete_val(payload.array.clone(), false));
        instrs.extend([
            i32_const(word(payload.elems.len())),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: payload.array.clone(),
            },
            set(&array),
        ]);

        BegunPayload {
            array,
            stored: BTreeSet::new(),
        }
    }

    fn element_instrs(
        &self,
        payload: &LiteralPayload<'a>,
        array: &curios_wasm::LocalName,
        index: usize,
    ) -> Vec<curios_wasm::Instr> {
        let mut instrs = vec![get(array), i32_const(word(index))];
        instrs.extend(self.load_value_instrs(&payload.elems[index], payload.load.clone()));
        instrs.push(curios_wasm::Instr::ArraySet {
            type_name: payload.array.clone(),
        });

        instrs
    }

    pub fn enter_frame(&mut self, frame: Frame<'a>) {
        match self {
            Self::Const { .. } => panic!("`Context` lacks frame stack"),
            Self::Closure { frames, .. } | Self::Function { frames, .. } => frames.push(frame),
        }
    }

    pub fn leave_frame(&mut self) -> Vec<curios_wasm::Instr> {
        match self {
            Self::Const { .. } => panic!("`Context` lacks frame stack"),
            Self::Closure { frames, .. } | Self::Function { frames, .. } => {
                frames.pop().expect("`Context` lacks frame").instrs
            }
        }
    }

    /// The preheader of the innermost natural loop the code being emitted stands in, which runs before each entry into that loop from outside; `None` outside every natural loop, where the code runs once each time its function does or, inside an irreducible component's dispatcher alone, has no one place it is entered from.
    pub fn loop_preheader(&mut self) -> Option<&mut Vec<curios_wasm::Instr>> {
        match self {
            Self::Const { .. } => None,
            Self::Closure { frames, .. } | Self::Function { frames, .. } => frames
                .iter_mut()
                .rev()
                .find(|frame| frame.blocks.iter().any(|(_, block)| block.is_loop_header()))
                .map(|frame| &mut frame.preheader),
        }
    }

    /// Leave a natural loop's frame, answering its preheader.
    pub fn leave_loop(&mut self) -> Vec<curios_wasm::Instr> {
        match self {
            Self::Const { .. } => panic!("`Context` lacks frame stack"),
            Self::Closure { frames, .. } | Self::Function { frames, .. } => {
                frames.pop().expect("`Context` lacks frame").preheader
            }
        }
    }

    pub fn this_frame(&mut self) -> Option<&mut Frame<'a>> {
        match self {
            Self::Const { .. } => None,
            Self::Closure { frames, .. } | Self::Function { frames, .. } => frames.last_mut(),
        }
    }

    pub fn find_local(&self, value_name: &EmissionValueName) -> Option<LocalData> {
        match self {
            Self::Const { .. } => None,
            Self::Closure { frames, .. } | Self::Function { frames, .. } => {
                frames.iter().rev().find_map(|frame| {
                    frame
                        .values
                        .get(value_name)
                        .map(|local_name| LocalData::new(local_name.clone()))
                        .or_else(|| frame.params.get(value_name).cloned())
                })
            }
        }
    }

    /// Whether the definition of `value_name` is a `Tuple`, `List` or `Row` construction — bound in a region in scope, or hoisted to a module const.
    ///
    /// Both halves are needed: `hoist` lifts a closed aggregate out of its region into a global, so a check reading frames alone answers `false` for exactly the constant ones.
    fn is_aggregate(&self, value_name: &EmissionValueName) -> bool {
        if self.table().is_aggregate_const(value_name) {
            return true;
        }

        match self {
            Self::Const { .. } => false,
            Self::Closure { frames, .. } | Self::Function { frames, .. } => frames
                .iter()
                .any(|frame| frame.aggregates.contains(value_name)),
        }
    }

    /// Refuse to hand an aggregate construction to a register.
    ///
    /// A `Tuple`, `List` or `Row` construction is a heap reference, so loading one at a scalar carrier emits `ref.cast (ref i31)` over a `struct.new`. That traps at run time, in a function far from whatever decided the carrier.
    ///
    /// **The representation analysis rules out what it can see, and the check holds the rest.** An aggregate's own definition offers `Offer::Never`, so no demand settles raw on *it*, and a parameter is offered a float only where every argument reaching it is one, and a word there or where its own type states one. An edge that hands an aggregate to a parameter stated a word stands in an arm no run takes: the shrinking pass ends it, and the verifier this crate runs first refuses one left (`Module::misplaced`, `curios-cps/src/kind.rs`), as it does an aggregate an operation reads as a scalar. What neither sees is *explication's*: `curios-explicate` must never route an aggregate into a parameter something reads as a scalar. It breaks where an immediate arm's binder is aliased to its scrutinee, leaving the payload no definition of its own to refuse the demand — which is why `curios_cps::Intrinsic::ImmediateGet` exists. Both halves of the population are checked, a region binding and a `hoist`ed const.
    ///
    /// A panic rather than a diagnostic, per this workspace's rule for invariants: a program's fault is reported to its author, but this crate's own broken contract is not something to emit code for.
    fn refuse_raw_aggregate(&self, value_name: &EmissionValueName, load_as: &LoadAs) {
        let raw = matches!(
            load_as,
            LoadAs::Nat | LoadAs::WireNat | LoadAs::WireInt | LoadAs::Flt
        );

        assert!(
            !(raw && self.is_aggregate(value_name)),
            "`{value_name}` is a `Tuple`/`List`/`Variant` construction loaded at the raw carrier {load_as:?}"
        );
    }

    pub fn find_block(&self, block_name: &EmissionBlockName) -> &BlockData<'a> {
        match self {
            Self::Const { .. } => panic!("`Context` lacks frame stack"),
            Self::Closure { frames, .. } | Self::Function { frames, .. } => frames
                .iter()
                .rev()
                .find_map(|frame| {
                    frame
                        .blocks
                        .iter()
                        .find_map(|(frame_block_name, block_data)| {
                            (&block_name == frame_block_name).then_some(block_data)
                        })
                })
                .unwrap_or_else(|| panic!("`Context` lacks block `{}`", block_name)),
        }
    }

    /// `producer`, which leaves a reference on the stack, followed by what reads that reference as `load_as` wants it — or, for a narrowing to a word, wrapped by it, since a narrowing consumes the reference where the producer leaves it.
    pub fn load_as_instrs(
        &self,
        producer: Vec<curios_wasm::Instr>,
        load_as: LoadAs,
        is_nullable: bool,
    ) -> Vec<curios_wasm::Instr> {
        let read = match load_as {
            LoadAs::Null => vec![],
            LoadAs::NonNull => match is_nullable {
                true => vec![curios_wasm::Instr::RefAsNonNull],
                false => vec![],
            },
            LoadAs::Concrete(type_name) => vec![self.table().enter(&type_name, false)],
            LoadAs::ConcreteOrNull(type_name) => vec![self.table().enter(&type_name, true)],
            LoadAs::Nat => return self.narrow_instrs(producer, BigHelper::Word),
            LoadAs::WireNat => return self.narrow_instrs(producer, BigHelper::NatWire),
            LoadAs::WireInt => return self.narrow_instrs(producer, BigHelper::IntWire),
            LoadAs::Flt => {
                vec![
                    curios_wasm::Instr::RefCast {
                        ref_type: curios_wasm::RefType {
                            is_nullable: false,
                            heap_type: curios_wasm::HeapType::Concrete(self.table().flt_type()),
                        },
                    },
                    curios_wasm::Instr::StructGet {
                        type_name: self.table().flt_type(),
                        field_name: self.table().special_field(),
                    },
                ]
            }
            LoadAs::Bytes | LoadAs::List => vec![rope_read(self.table(), &load_as)],
        };

        producer.into_iter().chain(read).collect()
    }

    /// Narrow the `Nat` or `Int` reference `producer` leaves to a machine integer: an i31 is its value read signed, and a boxed value is `boxed`'s to narrow — saturating to a word for a position or an `i64` for a shift count, refusing past the host wire's `i64`. A reference holding a word — a boxed `Bool`, byte or tag — is an i31 and takes the first arm.
    ///
    /// **The producer runs inside the narrowing, so no local holds the reference.** `br_on_cast_fail` tests the value it leaves: an i31 falls straight through to be read, and anything else branches out to the helper — one test where a `ref.test` and a `ref.cast` would make two, with the common case on the straight line. A block cannot consume a value from outside itself, which is why the producer runs in here rather than into a scratch local every narrowing in a function would write.
    pub fn narrow_instrs(
        &self,
        producer: Vec<curios_wasm::Instr>,
        boxed: BigHelper,
    ) -> Vec<curios_wasm::Instr> {
        let narrowed = curios_wasm::LabelName::from("narrowed");
        let large = curios_wasm::LabelName::from("large");
        let any = curios_wasm::RefType {
            is_nullable: true,
            heap_type: curios_wasm::HeapType::Abstract(curios_wasm::AbsHeapType::Any),
        };
        // A position takes a word; a shift count and the host wire take an `i64`, which an i31 reaches sign-extended.
        let (width, widen) = match boxed {
            BigHelper::Word => (curios_wasm::NumType::I32, None),
            _ => (
                curios_wasm::NumType::I64,
                Some(curios_wasm::Instr::I64ExtendI32S),
            ),
        };
        let small_path = [
            curios_wasm::Instr::BrOnCastFail {
                label_name: large.clone(),
                source_type: any.clone(),
                target_type: Table::int_type(),
            },
            curios_wasm::Instr::I31GetS,
        ]
        .into_iter()
        .chain(widen)
        .chain([curios_wasm::Instr::Br {
            label_name: narrowed.clone(),
        }]);

        vec![curios_wasm::Instr::Block {
            label_name: narrowed,
            block_type: curios_wasm::BlockType::Inline(curios_wasm::ValType::Num(width)),
            instructions: vec![
                curios_wasm::Instr::Block {
                    label_name: large,
                    block_type: curios_wasm::BlockType::Inline(curios_wasm::ValType::Ref(any)),
                    instructions: producer.into_iter().chain(small_path).collect(),
                },
                curios_wasm::Instr::Call {
                    func_name: self.table().big_func(boxed),
                },
            ],
        }]
    }

    /// A constructed length or capacity is held to its field's bound before narrowing; the scratch local belongs to this activation and the shared guard evaluates the producer once.
    pub fn length_instrs(&mut self, producer: Vec<curios_wasm::Instr>) -> Vec<curios_wasm::Instr> {
        let wide = self.push_local(
            "length",
            curios_wasm::ValType::Num(curios_wasm::NumType::I64),
        );
        self.table().length_instrs(producer, &wide)
    }

    /// Add two represented lengths through the shared checked sum, with a scratch local declared in this activation.
    pub fn length_sum_instrs(
        &mut self,
        lhs: Vec<curios_wasm::Instr>,
        rhs: Vec<curios_wasm::Instr>,
    ) -> Vec<curios_wasm::Instr> {
        let wide = self.push_local(
            "length",
            curios_wasm::ValType::Num(curios_wasm::NumType::I64),
        );
        self.table().length_sum_instrs(lhs, rhs, &wide)
    }

    /// A requested construction count crosses wide, like a shift count, then refuses past the 32-bit length bound. A position's saturation cannot stand in for this check.
    pub fn load_length_instrs(&mut self, value: &'a EmissionValueName) -> Vec<curios_wasm::Instr> {
        let producer = match self.table().raw_carrier(value) {
            Some(curios_cps::Repr::Nat | curios_cps::Repr::Length) => self
                .load_value_instrs(value, LoadAs::Nat)
                .into_iter()
                .chain([curios_wasm::Instr::I64ExtendI32U])
                .collect(),
            _ => self.narrow_instrs(
                self.load_value_instrs(value, LoadAs::Null),
                BigHelper::Count,
            ),
        };
        self.length_instrs(producer)
    }

    /// Coerce the value `producer` leaves in the register carrier its local is declared at, to what the reading position demands.
    ///
    /// The positions the analysis decided the carrier *for* want exactly what the register holds, and cost nothing — that is the whole point of deciding it. Every other position boxes the value back and then reads it the ordinary way, which is the "coercion at the disagreeing use" the analysis is built around: one `ref.i31` or one `struct.new`, set against the `ref.cast` plus `i31.get_u` that holding it boxed would have cost at *every* arithmetic use.
    fn raw_as_instrs(
        &self,
        producer: Vec<curios_wasm::Instr>,
        carrier: curios_cps::Repr,
        load_as: LoadAs,
    ) -> Vec<curios_wasm::Instr> {
        match (carrier, &load_as) {
            // A word is below `2³⁰` and a length below `2³²`, so either is already its narrowing to any position, and to either wire once widened unsigned.
            (curios_cps::Repr::Nat | curios_cps::Repr::Length, LoadAs::Nat)
            | (curios_cps::Repr::Flt, LoadAs::Flt) => producer,
            (
                curios_cps::Repr::Nat | curios_cps::Repr::Length,
                LoadAs::WireNat | LoadAs::WireInt,
            ) => producer
                .into_iter()
                .chain([curios_wasm::Instr::I64ExtendI32U])
                .collect(),
            _ => self.load_as_instrs(
                producer
                    .into_iter()
                    .chain(box_instrs(&carrier, self.table()))
                    .collect(),
                load_as,
                false,
            ),
        }
    }

    /// How a value must sit on the stack to be stored into `param`'s local: in its register carrier when that local is one, at the closure environment type it is declared at when it is one, and as a reference otherwise — null admitted either way, since the local is nullable.
    fn param_load(&self, param: &EmissionValueName) -> LoadAs {
        match self.table().raw_carrier(param) {
            Some(carrier) => LoadAs::of(&carrier),
            None => match self.table().static_type(param) {
                Some((type_name, _)) => LoadAs::ConcreteOrNull(type_name),
                None => LoadAs::Null,
            },
        }
    }

    /// How many results the call feeding this resume block hands over — the block's own parameter count, rather than a fixed one, so a callee returning a constructor as its fields needs no second source of truth.
    fn resume_arity(&self, resume: &EmissionBlockName) -> usize {
        self.find_block(resume).params().len()
    }

    /// Enter a resume block with `arity` values already on the stack, each in the carrier its parameter is held at, after anything but a direct call — whose results [`Self::call_resume_instrs`] enters at the callee's own positions.
    ///
    /// **A resume parameter here is a reference, with one exception the analysis is allowed to make.** `represent.rs` withdraws the register offer on every continuation a closure call, a cell operation or a call-shaped intrinsic returns to, because the emitter hands those results over as references and has no cheaper store to make. A host import is withdrawn the same way but for one wire type: an `Flt` result crosses back as a raw `f64`, so its parameter is held in a register and `local_type` declares it `f64`.
    ///
    /// The assert states the rest rather than trusting it — any *other* raw carrier here is a broken analysis, and it would otherwise surface as a wasm validation failure with nothing pointing back. `Repr::Flt` is admitted rather than the assert being dropped, because it is the only carrier a host result can legitimately arrive at, and every other one is a bug.
    fn resume_instrs(&self, resume: &EmissionBlockName, arity: usize) -> Vec<curios_wasm::Instr> {
        let block_data = self.find_block(resume);

        assert!(
            block_data.params().iter().all(|(name, _)| matches!(
                self.table().raw_carrier(name),
                None | Some(curios_cps::Repr::Flt)
            )),
            "resume block `{resume}` holds a parameter in a register, where a result arrives as a reference",
        );

        block_data.enter(arity)
    }

    pub fn load_value_instrs(
        &self,
        value_name: &'a EmissionValueName,
        load_as: LoadAs,
    ) -> Vec<curios_wasm::Instr> {
        self.refuse_raw_aggregate(value_name, &load_as);

        if let Some(field_data) = self.find_field(value_name) {
            let producer = vec![
                curios_wasm::Instr::LocalGet {
                    local_name: self.table().special_local(),
                },
                curios_wasm::Instr::RefCast {
                    ref_type: curios_wasm::RefType {
                        is_nullable: false,
                        heap_type: curios_wasm::HeapType::Concrete(field_data.type_name()),
                    },
                },
                curios_wasm::Instr::StructGet {
                    type_name: field_data.type_name(),
                    field_name: field_data.field_name(),
                },
            ];

            // A captured value is held in its field as it is held wherever it is read, so a field the representation holds in a register is read as that register is, and one declared at the type a load asks for is already one.
            match self.table().raw_carrier(value_name) {
                Some(carrier) => self.raw_as_instrs(producer, carrier, load_as),
                None => {
                    let load_as = self.declared_as(value_name, load_as);
                    self.load_as_instrs(producer, load_as, true)
                }
            }
        } else if let Some(local_data) = self.find_local(value_name) {
            let producer = vec![curios_wasm::Instr::LocalGet {
                local_name: local_data.local_name,
            }];

            // A local is held as the representation decided, a function's parameters among them, each declared as its function's type holds it; one declared at the type a load asks for is already one.
            match self.table().raw_carrier(value_name) {
                Some(carrier) => self.raw_as_instrs(producer, carrier, load_as),
                None => {
                    let load_as = self.declared_as(value_name, load_as);
                    self.load_as_instrs(producer, load_as, true)
                }
            }
        } else {
            // A read at the const's own register carrier takes its value, never the global's box: the global serves the reads that want a reference.
            if let Some((carrier, constant)) = self.table().const_register(value_name)
                && matches!(
                    (carrier, &load_as),
                    (curios_cps::Repr::Flt, LoadAs::Flt)
                        | (
                            curios_cps::Repr::Nat,
                            LoadAs::Nat | LoadAs::WireNat | LoadAs::WireInt
                        )
                )
            {
                return self.raw_as_instrs(vec![constant], carrier, load_as);
            }

            let producer = vec![curios_wasm::Instr::GlobalGet {
                global_name: self.table().find_const(value_name),
            }];

            // A hoisted closure's global is declared at its own environment type, null until the start function builds it.
            let nullable = self.table().static_type(value_name).is_some();
            let load_as = self.declared_as(value_name, load_as);
            self.load_as_instrs(producer, load_as, nullable)
        }
    }

    /// `load_as`, less the cast where `value_name`'s declaration — its local, its captured field or its global, each declared at [`Table::local_type`] — is already the heap type it casts to: only null is then ruled out, where the load rules it out.
    fn declared_as(&self, value_name: &EmissionValueName, load_as: LoadAs) -> LoadAs {
        match load_as {
            LoadAs::Concrete(target) if self.table().is_static(value_name, &target) => {
                LoadAs::NonNull
            }
            LoadAs::ConcreteOrNull(target) if self.table().is_static(value_name, &target) => {
                LoadAs::Null
            }
            load_as => load_as,
        }
    }

    pub fn jump_instrs(&self, target: &'a EmissionJumpTarget) -> Vec<curios_wasm::Instr> {
        let mut output = Vec::new();

        // The bare-forwarder sentinel is the function's own return, so whatever it carries leaves at the position the function's type holds that result at: a reference unless the representation raised the class's slot into a register. The count is the target's own, not a fixed one: a function returning a constructor as its fields returns as many values as the shape has, and the arity a jump carries is the arity the return delivers.
        if self.is_resume(&target.target) {
            let results = self.own_results();
            assert_eq!(
                results.len(),
                target.params.len(),
                "a return carries as many values as its function hands back",
            );
            for (arg, position) in target.params.iter().zip(results) {
                output.extend(match (arg, position.carrier()) {
                    (EmissionArg::Value(value_name), carrier) => self.load_value_instrs(
                        value_name,
                        carrier.map_or(LoadAs::Null, |carrier| LoadAs::of(&carrier)),
                    ),
                    // A return filler is absence: a reference result admits null, and lands in the caller's slot as the null a padded slot holds; a register result takes its carrier's zero.
                    (EmissionArg::Filler, Some(carrier)) => zero_instrs(carrier),
                    (EmissionArg::Filler, None) => null_instrs(),
                });
            }
            output.push(curios_wasm::Instr::Return);

            return output;
        }

        // Each argument is loaded the way the parameter it feeds is held, so an edge between two register-held parameters moves a register to a register. That is what carries a decision around a loop: without it the back edge would box on the way out and unbox on the way in, every iteration.
        let block_data = self.find_block(&target.target);
        for (index, arg) in target.params.iter().enumerate() {
            let param = block_data.params().get(index).map(|(param, _)| param);

            output.extend(match arg {
                EmissionArg::Value(value_name) => {
                    let load = match param {
                        Some(param) => self.param_load(param),
                        None => LoadAs::Null,
                    };
                    self.load_value_instrs(value_name, load)
                }
                // The one position whose carrier could not be known upstream: null, unless the analysis raised the parameter into a register, which has no null and takes its zero.
                EmissionArg::Filler => {
                    match param.and_then(|param| self.table().raw_carrier(param)) {
                        Some(carrier) => zero_instrs(carrier),
                        None => null_instrs(),
                    }
                }
            });
        }

        output.extend(block_data.enter(target.params.len()));

        output
    }

    pub fn match_instrs(&self, target: &'a EmissionMatchTarget) -> Vec<curios_wasm::Instr> {
        // A match with no arm at all, or a tag outside every case with no default, is an arm the theory proved impossible: reaching it is the compiler's fault, and the refusal says so.
        if target.cases.is_empty() && target.default.is_none() {
            return self.table().refuse_instrs(curios_cps::Panic::Invariant);
        }

        let default_instructions = match &target.default {
            Some(target) => self.jump_instrs(target),
            None => self.table().refuse_instrs(curios_cps::Panic::Invariant),
        };

        let sorted: Vec<(u32, &EmissionJumpTarget)> =
            target.cases.iter().map(|(&k, v)| (k, v)).collect();

        if is_sequential_from_zero(&target.cases) {
            if let [(_, jump_target)] = sorted.as_slice() {
                self.load_value_instrs(&target.operand, LoadAs::Nat)
                    .into_iter()
                    .chain([
                        curios_wasm::Instr::I32Eqz,
                        curios_wasm::Instr::If {
                            label_name: self.table().special_label(),
                            block_type: curios_wasm::BlockType::Empty,
                            then_instructions: self.jump_instrs(jump_target),
                            else_instructions: default_instructions,
                        },
                    ])
                    .collect()
            } else if let ([(_, zero_target), (_, one_target)], None) =
                (sorted.as_slice(), &target.default)
            {
                // Cases `{0, 1}` with nothing else reachable: the operand is 0 or 1 by construction, so a conditional branch decides it. This is every `Bool` match — `Rhs::SwitchBool` lowers as exactly these cases with no default — and every exhaustive two-constructor tag. A `br_table` here is a bounds check, a `csel`, a dependent load and an indirect branch where `if` is one compare, and nothing below the emitter narrows it: Cranelift's aarch64 rule builds a `JTSequence` whatever the table's size, and Binaryen leaves a two-entry table alone.
                //
                // Two cases *with* a default is three outcomes, not two, so it falls through to the compare chain below rather than here.
                self.load_value_instrs(&target.operand, LoadAs::Nat)
                    .into_iter()
                    .chain([curios_wasm::Instr::If {
                        label_name: self.table().special_label(),
                        block_type: curios_wasm::BlockType::Empty,
                        then_instructions: self.jump_instrs(one_target),
                        else_instructions: self.jump_instrs(zero_target),
                    }])
                    .collect()
            } else if sorted.len() == 2 {
                self.binary_search_instrs(&target.operand, &sorted, default_instructions)
            } else {
                let label_names = sorted
                    .iter()
                    .enumerate()
                    .map(|(index, (_, jump_target))| {
                        (
                            curios_wasm::LabelName::from(format!("case${index}")),
                            self.jump_instrs(jump_target),
                        )
                    })
                    .collect::<Vec<_>>();

                let label_name = curios_wasm::LabelName::from("tail");

                let instructions = self
                    .load_value_instrs(&target.operand, LoadAs::Nat)
                    .into_iter()
                    .chain([curios_wasm::Instr::BrTable {
                        label_names: label_names
                            .iter()
                            .map(|(label_name, _)| label_name.clone())
                            .collect(),
                        label_name: label_name.clone(),
                    }])
                    .collect();

                label_names
                    .into_iter()
                    .chain([(label_name, default_instructions)])
                    .rev()
                    .fold(instructions, |instructions, (block_label, block_body)| {
                        iter::once(curios_wasm::Instr::Block {
                            label_name: block_label,
                            block_type: curios_wasm::BlockType::Empty,
                            instructions,
                        })
                        .chain(block_body)
                        .collect()
                    })
            }
        } else {
            self.binary_search_instrs(&target.operand, &sorted, default_instructions)
        }
    }

    fn binary_search_instrs(
        &self,
        operand: &'a EmissionValueName,
        cases: &[(u32, &'a EmissionJumpTarget)],
        default_instructions: Vec<curios_wasm::Instr>,
    ) -> Vec<curios_wasm::Instr> {
        match cases {
            [] => default_instructions,
            [(value, jump_target)] => self
                .load_value_instrs(operand, LoadAs::Nat)
                .into_iter()
                .chain([
                    curios_wasm::Instr::I32Const {
                        value: *value as i32,
                    },
                    curios_wasm::Instr::I32Eq,
                    curios_wasm::Instr::If {
                        label_name: curios_wasm::LabelName::from("eq"),
                        block_type: curios_wasm::BlockType::Empty,
                        then_instructions: self.jump_instrs(jump_target),
                        else_instructions: default_instructions,
                    },
                ])
                .collect(),
            _ => {
                let mid = cases.len() / 2;
                let (pivot, _) = cases[mid];
                let left =
                    self.binary_search_instrs(operand, &cases[..mid], default_instructions.clone());
                let right = self.binary_search_instrs(operand, &cases[mid..], default_instructions);
                self.load_value_instrs(operand, LoadAs::Nat)
                    .into_iter()
                    .chain([
                        curios_wasm::Instr::I32Const {
                            value: pivot as i32,
                        },
                        curios_wasm::Instr::I32LtU,
                        curios_wasm::Instr::If {
                            label_name: curios_wasm::LabelName::from("lt"),
                            block_type: curios_wasm::BlockType::Empty,
                            then_instructions: left,
                            else_instructions: right,
                        },
                    ])
                    .collect()
            }
        }
    }

    pub fn call_direct_instrs(
        &mut self,
        target: &'a EmissionFunctionName,
        params: &'a [EmissionArg],
        resume: &'a EmissionBlockName,
    ) -> Vec<curios_wasm::Instr> {
        let mut output = Vec::new();
        let callee = self.table().find_func(target);
        let signature = callee.signature();

        if params.len() != signature.params.len() {
            panic!(
                "call to `{}` expects {} params, got {}",
                target,
                signature.params.len(),
                params.len(),
            );
        }

        // Each argument is loaded the way the callee's parameter is held, as an edge loads its own: a register where the representation decided one across the call, and a reference — a filler crossing as null — where the callee is entered through a uniform position.
        for (arg, position) in params.iter().zip(&signature.params) {
            output.extend(match (arg, position.carrier()) {
                (EmissionArg::Value(value_name), _) => {
                    self.load_value_instrs(value_name, position.load_as(self.table()))
                }
                (EmissionArg::Filler, Some(carrier)) => zero_instrs(carrier),
                (EmissionArg::Filler, None) => null_instrs(),
            });
        }

        if self.is_resume(resume) {
            // `return_call` hands the callee's results straight out of this function, so the two must hold them alike; the representation decides a tail-call class's results as one, and this states it rather than trusting it.
            assert_eq!(
                signature.results,
                self.own_results(),
                "`{target}` is tail-called from a function handing its results back otherwise",
            );
            output.push(curios_wasm::Instr::ReturnCall {
                func_name: callee.func_name(),
            });
        } else {
            output.push(curios_wasm::Instr::Call {
                func_name: callee.func_name(),
            });

            output.extend(self.call_resume_instrs(resume, &signature.results));
        }

        output
    }

    /// Enter the block a direct call resumes into with the callee's results on the stack, each at the position its signature holds it at. The block is the one minted for the call, whose parameters hold each result as it arrives: what a result feeds is loaded as that is held where the block jumps on, so a result raised into a register is boxed once, there, for a parameter its uses read only as a reference.
    fn call_resume_instrs(
        &self,
        resume: &'a EmissionBlockName,
        results: &[Position],
    ) -> Vec<curios_wasm::Instr> {
        let block = self.find_block(resume);
        assert!(
            block
                .params()
                .iter()
                .map(|(param, _)| self.table().raw_carrier(param))
                .eq(results.iter().map(|result| result.carrier())),
            "resume block `{resume}` holds each result as its callee hands it back",
        );
        block.enter(results.len())
    }

    pub fn call_indirect_instrs(
        &self,
        target: &'a EmissionValueName,
        params: &'a [EmissionArg],
        resume: &'a EmissionBlockName,
    ) -> Vec<curios_wasm::Instr> {
        let arity = params.len();
        self.dispatch_instrs(
            target,
            params,
            resume,
            arity,
            self.table().clsr_table(arity),
        )
    }

    /// The call of the closure `target`'s heap entry: `params` are its arguments and then the continuation, dispatched on the closure's own index through the heap table of its arity.
    pub fn call_heap_instrs(
        &self,
        target: &'a EmissionValueName,
        params: &'a [EmissionArg],
        resume: &'a EmissionBlockName,
    ) -> Vec<curios_wasm::Instr> {
        let arity = params.len() - 1;
        self.dispatch_instrs(
            target,
            params,
            resume,
            arity,
            self.table().heap_table(arity),
        )
    }

    /// A call through `table` of the body at the index the closure `target`, of `arity`, carries, typed at as many parameters as `params` holds.
    fn dispatch_instrs(
        &self,
        target: &'a EmissionValueName,
        params: &'a [EmissionArg],
        resume: &'a EmissionBlockName,
        arity: usize,
        table_name: curios_wasm::TableName,
    ) -> Vec<curios_wasm::Instr> {
        let mut output = Vec::new();
        let envr_type = self.table().find_envr_type(arity);
        let clsr_type = self.table().find_clsr_type(params.len());

        output.extend(self.load_value_instrs(target, LoadAs::NonNull));

        // A closure's parameters arrive boxed through its arity's signature, so a filler is null with no register to consider.
        for arg in params {
            output.extend(match arg {
                EmissionArg::Value(value_name) => self.load_value_instrs(value_name, LoadAs::Null),
                EmissionArg::Filler => null_instrs(),
            });
        }

        output.extend(self.load_value_instrs(target, LoadAs::Concrete(envr_type.clone())));

        // The special field is the body's `i32` table index; `call_indirect` reads the funcref out of the table itself, so nothing here materializes one.
        output.push(curios_wasm::Instr::StructGet {
            type_name: envr_type,
            field_name: self.table().special_field(),
        });

        if self.is_resume(resume) {
            output.push(curios_wasm::Instr::ReturnCallIndirect {
                table_name,
                type_name: clsr_type,
            });
        } else {
            output.push(curios_wasm::Instr::CallIndirect {
                table_name,
                type_name: clsr_type,
            });

            output.extend(self.resume_instrs(resume, self.resume_arity(resume)));
        }

        output
    }

    pub fn tail_instrs(&mut self, tail: &'a EmissionTail) -> Vec<curios_wasm::Instr> {
        match tail {
            EmissionTail::Jump(target) => self.jump_instrs(target),
            EmissionTail::Match(target) => self.match_instrs(target),
            EmissionTail::Call(EmissionCallTarget::Direct {
                target,
                params,
                resume,
            }) => self.call_direct_instrs(target, params, resume),
            EmissionTail::Call(EmissionCallTarget::Indirect {
                target,
                params,
                resume,
            }) => self.call_indirect_instrs(target, params, resume),
            EmissionTail::Call(EmissionCallTarget::Heap {
                target,
                params,
                resume,
            }) => self.call_heap_instrs(target, params, resume),
            EmissionTail::Host(host) => self.host_instrs(host),
            EmissionTail::Cell(cell) => self.cell_instrs(cell),
            EmissionTail::Box(target) => self.box_instrs(target),
            EmissionTail::Frame(frame) => self.frame_instrs(frame),
            EmissionTail::Panic(panic) => self.table().refuse_instrs(*panic),
            // An arm the theory proved impossible, carried down as `curios_cps::Node::Unreachable`; reaching it is a compiler bug, which is what the refusal reports.
            EmissionTail::Unreachable => self.table().refuse_instrs(curios_cps::Panic::Invariant),
        }
    }

    /// Resume after a host op that returns `results` stack values into a record-defining block. Such a resume always defines a value, so it can never be the bare-forwarder sentinel.
    fn host_multi_resume(
        &self,
        output: &mut Vec<curios_wasm::Instr>,
        resume: &EmissionBlockName,
        results: usize,
    ) {
        assert!(
            !self.is_resume(resume),
            "multi-result host resume cannot be the sentinel"
        );
        output.extend(self.resume_instrs(resume, results));
    }

    /// Resume after a host op whose single result already matches the function's anyref return shape: return it directly on the sentinel, else enter the resume block with one value.
    fn host_single_resume(&self, output: &mut Vec<curios_wasm::Instr>, resume: &EmissionBlockName) {
        if self.is_resume(resume) {
            output.push(curios_wasm::Instr::Return);
        } else {
            output.extend(self.resume_instrs(resume, self.resume_arity(resume)));
        }
    }

    /// What an option of `reference` that holds a value enters as, the value as it crossed on the stack: a list of one, its value having entered as it does alone.
    fn held_embed_instrs(&self, reference: WireReference) -> Vec<curios_wasm::Instr> {
        let mut output = self.wire_embed_instrs(reference);
        output.extend([
            curios_wasm::Instr::ArrayNewFixed {
                type_name: self.table().elems_type(),
                length: 1,
            },
            curios_wasm::Instr::Call {
                func_name: self.table().list_embed_func(),
            },
        ]);

        output
    }

    /// The wire→rope step for a host call's reference result: it re-enters as a host-built flat payload and is embedded into a fresh leaf — deeply for `List(Bytes)`, whose elements the host lowered as raw `$bytes`, and out of `$longs` or `$words` for a list of scalars, each element boxed as a lone result is. A `Bytes` result is then normalised, so a small host answer enters the guest world already canonical. A `Handle` enters as the reference it is, alone or as an element, and is null where the reply carries none.
    fn wire_embed_instrs(&self, reference: WireReference) -> Vec<curios_wasm::Instr> {
        let embed = match reference {
            // A handle enters as the reference it is.
            WireReference::Handle => return vec![],
            WireReference::Bytes => {
                return vec![
                    curios_wasm::Instr::Call {
                        func_name: self.table().bytes_embed_func(),
                    },
                    curios_wasm::Instr::Call {
                        func_name: self.table().bytes_norm_func(),
                    },
                ];
            }
            WireReference::Option(WireLeaf::Bytes) => {
                return self.held_embed_instrs(WireReference::Bytes);
            }
            WireReference::Option(WireLeaf::Handle) => {
                return self.held_embed_instrs(WireReference::Handle);
            }
            WireReference::List(inner) | WireReference::Option(inner) => match inner {
                WireLeaf::Bytes => self.table().list_bytes_embed_func(),
                WireLeaf::Handle => self.table().list_embed_func(),
                WireLeaf::Nat => self.table().scalars_embed_func(ScalarLeaf::Nat),
                WireLeaf::Int => self.table().scalars_embed_func(ScalarLeaf::Int),
                WireLeaf::Bool => self.table().scalars_embed_func(ScalarLeaf::Bool),
            },
        };

        vec![curios_wasm::Instr::Call { func_name: embed }]
    }

    /// Load `operands` at their wire types, force each reference to its flat payload, and call `function`'s import — the half of a host call that does not depend on whether it returns.
    fn host_call_instrs(
        &mut self,
        function: &Arc<ForeignFunction>,
        operands: &'a [EmissionValueName],
    ) -> Vec<curios_wasm::Instr> {
        let params = function.signature().imported_params();

        assert_eq!(
            operands.len(),
            params.len(),
            "{} operand count does not match its signature",
            function.name()
        );

        let mut output = Vec::new();
        for (operand, wire_type) in operands.iter().zip(&params) {
            output.extend(self.load_value_instrs(operand, wire_type.into()));
            output.extend(wire_forced(self.table(), wire_type));

            if let WireType::Option(leaf) = wire_type {
                output.extend(self.option_instrs(*leaf, self.table().wire_type(wire_type)));
            }
        }

        output.push(curios_wasm::Instr::Call {
            func_name: self.table().host_func(function),
        });

        output
    }

    /// The option of `leaf` whose flat list of none or one is on the stack, as it crosses at `val_type`: null where it holds none; where it holds a value, that value where it is a reference, loaded and forced as it is alone, and the list where it is a scalar, which has no null. A handle is asserted not to be null, since a null would cross as the `none` it is not; a `Bytes` is read by a cast that refuses one.
    fn option_instrs(
        &mut self,
        leaf: WireLeaf,
        val_type: curios_wasm::ValType,
    ) -> Vec<curios_wasm::Instr> {
        let held = match leaf {
            WireLeaf::Nat | WireLeaf::Int | WireLeaf::Bool => {
                let forced = self.push_local("option", val_type.clone());
                let mut output = vec![set(&forced), get(&forced)];
                output.extend(null_instrs());
                output.extend([
                    get(&forced),
                    curios_wasm::Instr::ArrayLen,
                    curios_wasm::Instr::Select {
                        val_types: vec![val_type],
                    },
                ]);

                return output;
            }
            WireLeaf::Bytes => iter::once(rope_read(self.table(), &LoadAs::Bytes))
                .chain(wire_forced(self.table(), &WireType::Bytes))
                .collect(),
            WireLeaf::Handle => vec![curios_wasm::Instr::RefAsNonNull],
        };
        let elems = self.table().elems_type();
        let forced = self.push_local("option", concrete_val(elems.clone(), true));
        let mut then_instructions = vec![
            get(&forced),
            curios_wasm::Instr::I32Const { value: 0 },
            curios_wasm::Instr::ArrayGet { type_name: elems },
        ];
        then_instructions.extend(held);

        vec![
            set(&forced),
            get(&forced),
            curios_wasm::Instr::ArrayLen,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("held"),
                block_type: curios_wasm::BlockType::Inline(val_type),
                then_instructions,
                else_instructions: null_instrs(),
            },
        ]
    }

    /// Emit a host intrinsic call in tail position, then branch to its resume. Models `call_direct_instrs`: load operands, call the host import, then either fall through to the function's return (when the resume happens to be the sentinel) or branch into the resume block, through the dispatcher where the block is one it holds.
    pub fn host_instrs(&mut self, host: &'a EmissionHostTarget) -> Vec<curios_wasm::Instr> {
        let mut output = Vec::new();

        match host {
            EmissionHostTarget::Foreign {
                function,
                operands,
                resume,
            } => {
                output.extend(self.host_call_instrs(function, operands));

                // A scalar result crosses as the number it is and is boxed here, where every box is this crate's to build (see `Table::wire_type`), and a reference crosses as a flat payload and is embedded back into a rope. Both work on the top of the stack only, so a row with a result to box, or a reference below the top, waits its results out in locals of their own and brings them back in order, boxing or embedding each where it stands. A row with neither at most embeds its last result, which is already on top. Nothing is checked on the way: a reply is a value of its wire type because whatever answered the row lowered it as one.
                let results = function.signature().imported_results();
                let reference = |wire_type: &WireType| match wire_type.shape() {
                    WireShape::Reference(reference) => Some(reference),
                    WireShape::Scalar(_) => None,
                };

                if results.iter().any(|wire_type| {
                    matches!(
                        wire_type,
                        WireType::Nat | WireType::Bool | WireType::Byte | WireType::Int
                    ) || wire_type.admits_null()
                }) || results
                    .iter()
                    .rev()
                    .skip(1)
                    .any(|wire_type| reference(wire_type).is_some())
                {
                    let waiting = results
                        .iter()
                        .map(|wire_type| {
                            let val_type = nullable(self.table().wire_type(wire_type));

                            (*wire_type, self.push_local("result", val_type))
                        })
                        .collect::<Vec<_>>();

                    output.extend(waiting.iter().rev().map(|(_, local)| set(local)));

                    for (wire_type, local) in &waiting {
                        output.push(get(local));
                        match wire_type.shape() {
                            // `none` crosses as null and enters as the empty list; `some` crosses as its value or, for a scalar, its list of one, and enters as a list of one either way.
                            WireShape::Reference(reference) if wire_type.admits_null() => {
                                let mut embedded =
                                    vec![get(local), curios_wasm::Instr::RefAsNonNull];
                                embedded.extend(self.wire_embed_instrs(reference));

                                output.extend([
                                    curios_wasm::Instr::RefIsNull,
                                    curios_wasm::Instr::If {
                                        label_name: curios_wasm::LabelName::from("option"),
                                        block_type: curios_wasm::BlockType::Inline(concrete_val(
                                            self.table().list_rope_type(),
                                            false,
                                        )),
                                        then_instructions: vec![curios_wasm::Instr::GlobalGet {
                                            global_name: self.table().list_empty_global(),
                                        }],
                                        else_instructions: embedded,
                                    },
                                ]);
                            }
                            // A handle is null where the reply carries none, so it is held to nothing.
                            WireShape::Reference(WireReference::Handle) => {}
                            WireShape::Reference(reference) => {
                                output.push(curios_wasm::Instr::RefAsNonNull);
                                output.extend(self.wire_embed_instrs(reference));
                            }
                            // An `Flt`, which has no box, never resumes into the sentinel: a row that answers one answers its lane's token beside it, and `host_multi_resume` refuses the sentinel.
                            WireShape::Scalar(scalar) => {
                                output.extend(self.table().box_word_instrs(scalar));
                            }
                        }
                    }
                } else if let Some(reference) = results.last().and_then(reference) {
                    output.extend(self.wire_embed_instrs(reference));
                }

                match results.len() {
                    // A row that returns answers its lane's token last (`WireSignature::imported_results`), and a call of one that does not is a `Halt`, which resumes nowhere (`curios-cps`'s verifier refuses it a continuation).
                    0 => unreachable!("a host call that resumes answers its lane's token"),
                    1 => self.host_single_resume(&mut output, resume),
                    results => self.host_multi_resume(&mut output, resume, results),
                }
            }
            // Nothing resumes after a call that does not return, so nothing is emitted for a return but the instruction that says none arrives.
            EmissionHostTarget::Halt { function, operands } => {
                output.extend(self.host_call_instrs(function, operands));
                output.push(curios_wasm::Instr::Unreachable);
            }
        }

        output
    }
}

#[derive(Debug, Clone)]
pub enum LoadAs {
    Null,
    NonNull,
    Concrete(curios_wasm::TypeName),
    /// The same cast, admitting null. A row slot its constructor does not write holds null, and a region split into its slots and rebuilt travels that null back through this store — so the position that fills a typed slot is the one position whose cast must not trap on it.
    ConcreteOrNull(curios_wasm::TypeName),
    /// A machine word: a `Bool`, a byte, a tag, or a `Nat` narrowed where a position, a count or a key is asked for — exact below `2³² - 1`, saturating there.
    Nat,
    /// A `Nat` narrowed to the host wire's `i64`, read unsigned, refusing one at or past `2⁶⁴`.
    WireNat,
    /// An `Int` narrowed to the host wire's `i64`, refusing one outside `[-2⁶³, 2⁶³)`.
    WireInt,
    Flt,
    Bytes,
    List,
}

/// The zero of one row slot: the register zero for a scalar carrier, and a null for every reference, a declared heap type or the uniform one.
///
/// A reference slot takes `ref.null none` rather than the boxed zero because the boxed zero is not of a declared heap type — and because null is what a filler *means*, where an `i31` zero is a perfectly good `Nat` standing in a position that holds no value at all.
pub fn slot_zero_instrs(slot: curios_cps::Slot) -> Vec<curios_wasm::Instr> {
    match slot {
        curios_cps::Slot::Tag | curios_cps::Slot::Nat => {
            vec![curios_wasm::Instr::I32Const { value: 0 }]
        }
        curios_cps::Slot::Flt => vec![curios_wasm::Instr::F64Const { value: 0.0 }],
        curios_cps::Slot::List
        | curios_cps::Slot::Closure(_)
        | curios_cps::Slot::Row(_)
        | curios_cps::Slot::Opaque => null_instrs(),
    }
}

/// Absence as a reference: the null every nullable position admits, which is what a filler is wherever a reference rather than a register receives it.
pub fn null_instrs() -> Vec<curios_wasm::Instr> {
    vec![curios_wasm::Instr::RefNull {
        heap_type: curios_wasm::HeapType::Abstract(curios_wasm::AbsHeapType::None),
    }]
}

/// Absence in a register: the zero of the carrier, since a register has no null. A packed carrier is small-canonical, so its zero is the empty immediate.
pub fn zero_instrs(carrier: curios_cps::Repr) -> Vec<curios_wasm::Instr> {
    match carrier {
        curios_cps::Repr::Nat | curios_cps::Repr::Length => {
            vec![curios_wasm::Instr::I32Const { value: 0 }]
        }
        curios_cps::Repr::Flt => vec![curios_wasm::Instr::F64Const { value: 0.0 }],
        curios_cps::Repr::Bytes => vec![
            curios_wasm::Instr::I32Const { value: 0 },
            curios_wasm::Instr::RefI31,
        ],
        curios_cps::Repr::Number | curios_cps::Repr::List | curios_cps::Repr::Ref => null_instrs(),
    }
}

/// How a value in its register carrier is boxed back into a reference: an `i31ref` for a word, which lies below `2³⁰` and so is already the i31 a `Bool`, a byte, a tag or a small `Nat` is; `big/of_u64` for a length, an i31 below `2³⁰` and a boxed magnitude past it; the `Flt` struct for `f64`; and nothing at all for a representation that already names one.
///
/// The dual of [`LoadAs::of`], and the reason this reads a [`curios_cps::Repr`] rather than a dedicated enum: a projection or a list read yields whatever was stored, so "no boxing" is a representation rather than a missing one.
pub fn box_instrs(repr: &curios_cps::Repr, table: &Table) -> Vec<curios_wasm::Instr> {
    match repr {
        curios_cps::Repr::Nat => vec![curios_wasm::Instr::RefI31],
        curios_cps::Repr::Length => vec![
            curios_wasm::Instr::I64ExtendI32U,
            curios_wasm::Instr::Call {
                func_name: table.big_func(BigHelper::OfU64),
            },
        ],
        curios_cps::Repr::Flt => vec![curios_wasm::Instr::StructNew {
            type_name: table.flt_type(),
        }],
        curios_cps::Repr::Number
        | curios_cps::Repr::Bytes
        | curios_cps::Repr::List
        | curios_cps::Repr::Ref => vec![],
    }
}

impl LoadAs {
    /// The load that realises a representation the IR states.
    ///
    /// This is the whole of the translation between [`curios_cps::Repr`] — what an operation declares it reads, or what a register, a parameter or a result is held at — and the instructions that deliver it: a load made by a representation the IR states has this one realisation. A lowering that writes its own instructions over an operand, as the ropes' and the big numbers' do, names the load those need itself, and nothing here holds it to what the intrinsic roster declares of that operand.
    ///
    /// `Repr::Ref` maps to `Null` rather than `NonNull`: an uninterpreted operand is passed along exactly as stored, and asserting non-nullness of a value nothing reads would emit an instruction for no reader.
    pub fn of(repr: &curios_cps::Repr) -> Self {
        match repr {
            // A length is read as a position is: narrowed to a word read unsigned, which is what it already is.
            curios_cps::Repr::Nat | curios_cps::Repr::Length => Self::Nat,
            curios_cps::Repr::Flt => Self::Flt,
            curios_cps::Repr::Bytes => Self::Bytes,
            curios_cps::Repr::List => Self::List,
            // A `Nat` or `Int` operand is handed on as the reference it is; the lowering reading it tests and unboxes it itself, and takes a register-held word without this load.
            curios_cps::Repr::Number | curios_cps::Repr::Ref => Self::Null,
        }
    }
}

/// The read that takes a reference to the rope `load_as` names, `Bytes` or `List`. A packed value is small-canonical — an immediate inside its envelope, a rope past it — so a position demanding the rope goes through the box helper, which materialises an immediate and casts (trapping on null) as a bare cast would; a list is entered by its cast.
fn rope_read(table: &Table, load_as: &LoadAs) -> curios_wasm::Instr {
    match load_as {
        LoadAs::Bytes => curios_wasm::Instr::Call {
            func_name: table.bytes_box_func(),
        },
        LoadAs::List => table.enter(&table.list_rope_type(), false),
        _ => unreachable!("only `Bytes` and `List` are ropes"),
    }
}

/// The rope→wire step for a host argument crossing to the host: a reference param crosses as a flat payload exactly its run, since a host lifts the whole array, so the loaded rope is taken exact first — deeply for `List(Bytes)`, whose *elements* the host lifts as raw `$bytes`, and not at all for a `Handle`, alone or as an element, which crosses as the reference it is, and into `$longs` or `$words` for a list of scalars, each element narrowed as a lone argument is. An option of a reference is taken exact alone, its value read out of that list where it crosses (`option_instrs`).
fn wire_forced(table: &Table, wire_type: &WireType) -> Vec<curios_wasm::Instr> {
    let force = match wire_type {
        // No rope to force: a scalar's load leaves the number that crosses.
        WireType::Nat | WireType::Bool | WireType::Byte | WireType::Int | WireType::Flt => {
            return vec![];
        }
        // A handle crosses as the reference it is.
        WireType::Handle => return vec![],
        WireType::Bytes => table.bytes_exact_func(),
        WireType::Option(WireLeaf::Bytes | WireLeaf::Handle) => table.list_exact_func(),
        WireType::List(inner) | WireType::Option(inner) => match inner {
            WireLeaf::Bytes => table.list_bytes_force_func(),
            WireLeaf::Handle => table.list_exact_func(),
            WireLeaf::Nat => table.scalars_force_func(ScalarLeaf::Nat),
            WireLeaf::Int => table.scalars_force_func(ScalarLeaf::Int),
            WireLeaf::Bool => table.scalars_force_func(ScalarLeaf::Bool),
        },
    };

    vec![curios_wasm::Instr::Call { func_name: force }]
}

/// How a host-import operand of the given wire type is loaded at the call site: a `Bool` or a `Byte` as its word, a `Nat` or `Int` narrowed to the wire's `i64` — refusing a value the wire cannot carry, the one narrowing that refuses — `Flt` read out of its box, the rope shapes cast to their base type, and a `Handle` taken as the uniform reference it is — the force step to the flat wire payload follows in [`wire_forced`].
impl From<&WireType> for LoadAs {
    fn from(wire_type: &WireType) -> LoadAs {
        match wire_type {
            WireType::Bool | WireType::Byte => LoadAs::Nat,
            WireType::Nat => LoadAs::WireNat,
            WireType::Int => LoadAs::WireInt,
            WireType::Flt => LoadAs::Flt,
            WireType::Bytes => LoadAs::Bytes,
            WireType::Handle => LoadAs::Null,
            WireType::List(_) | WireType::Option(_) => LoadAs::List,
        }
    }
}
