use {
    super::{
        BigHelper, Chunk, EmissionBlockName, EmissionBody, EmissionClosure, EmissionClosureName,
        EmissionData, EmissionFunction, EmissionFunctionName, EmissionModule, EmissionValue,
        EmissionValueName, FltHelper, LoadAs, call, concrete_val, emitted_name, field_get,
        field_set, get, i32_const, i64_const, refuse_func_name, tee, when,
    },
    curios_abi::{Carrier, ForeignFunction, Namespace, WireScalar, WireType},
    curios_num::{Integer, Natural},
    std::{
        cell::{OnceCell, RefCell},
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        sync::Arc,
    },
};

/// What a list a host reads or answers flat holds, one number an element: the leaves of [`WireLeaf`](curios_abi::WireLeaf) that are no reference, the others crossing as their payloads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScalarLeaf {
    Nat,
    Int,
    Bool,
    Flt,
}

impl ScalarLeaf {
    /// How the leaf is spelled in its helpers' names.
    fn name(self) -> &'static str {
        match self {
            Self::Nat => "nat",
            Self::Int => "int",
            Self::Bool => "bool",
            Self::Flt => "flt",
        }
    }

    /// The number an element of it crosses as.
    pub fn scalar(self) -> WireScalar {
        match self {
            Self::Nat => WireScalar::Nat,
            Self::Int => WireScalar::Int,
            Self::Bool => WireScalar::Bool,
            Self::Flt => WireScalar::Flt,
        }
    }
}

#[derive(Debug, Clone)]
pub struct FieldData {
    type_name: curios_wasm::TypeName,
    field_name: curios_wasm::FieldName,
}

impl FieldData {
    pub fn new(type_name: curios_wasm::TypeName, field_name: curios_wasm::FieldName) -> Self {
        Self {
            type_name,
            field_name,
        }
    }

    pub fn type_name(&self) -> curios_wasm::TypeName {
        self.type_name.clone()
    }

    pub fn field_name(&self) -> curios_wasm::FieldName {
        self.field_name.clone()
    }
}

/// The shapes a rope takes, each a final type of its own under the carrier's base, whose `tag` tells them apart.
#[derive(Debug, Clone, Copy)]
pub enum Shape {
    /// Zero, which is what asks for a leaf by `i32.eqz`.
    Leaf = 0,
    Node = 1,
    View = 2,
    /// A list's alone ([`VersionData`]).
    Version = 3,
}

impl Shape {
    /// The shape's tag, an i32 on the stack.
    pub fn tag(self) -> curios_wasm::Instr {
        i32_const(self as i32)
    }
}

/// The name bundle for one internal rope carrier (`$rope/bytes` or `$rope/list`): the base struct every helper takes, its `leaf`/`node`/`view` subtypes and a list's `version`, the block type a reference enters the base through, the flat payload array, the room record both carriers share, and every field name — one handle to thread through the op emitters so packed `Bytes` and `List` share their emission code.
#[derive(Debug, Clone)]
pub struct RopeData {
    pub base: curios_wasm::TypeName,
    /// `[anyref] -> [(ref $base)]`, the type of the block `Table::enter` builds.
    pub enter: curios_wasm::TypeName,
    /// `[anyref] -> [(ref null $base)]`, the type of the block `Table::enter` builds where a null passes.
    pub enter_or_null: curios_wasm::TypeName,
    pub leaf: curios_wasm::TypeName,
    pub node: curios_wasm::TypeName,
    pub view: curios_wasm::TypeName,
    pub payload: curios_wasm::TypeName,
    pub room: curios_wasm::TypeName,
    pub tag_field: curios_wasm::FieldName,
    pub len_field: curios_wasm::FieldName,
    pub payload_field: curios_wasm::FieldName,
    pub left_field: curios_wasm::FieldName,
    pub right_field: curios_wasm::FieldName,
    pub cache_field: curios_wasm::FieldName,
    pub room_field: curios_wasm::FieldName,
    pub extent_field: curios_wasm::FieldName,
    pub base_field: curios_wasm::FieldName,
    pub offset_field: curios_wasm::FieldName,
    /// The fourth shape, a list's alone: what an update answers and the next one writes in place.
    pub version: Option<VersionData>,
}

/// What a list's version is made of beside its rope: the run itself, or what one update changed of it ([README](../README.md#a-list-that-is-written-has-a-version)).
#[derive(Debug, Clone)]
pub struct VersionData {
    pub type_name: curios_wasm::TypeName,
    /// `$list/version/payload (ref $rope/list/version) -> (ref $elems)`: the version's payload, one of its own where it had handed its own on.
    pub payload_func: curios_wasm::FuncName,
    /// 1 where its payload is never written again, since something reads it as a run that does not change, and 0 where the next update may write it.
    pub sealed_field: curios_wasm::FieldName,
    /// How many versions stand behind it, one for each update since a payload was last copied.
    pub behind_field: curios_wasm::FieldName,
    /// Of a version that handed its payload on, the index that update wrote.
    pub index_field: curios_wasm::FieldName,
    /// Of a version that handed its payload on, what stood at that index.
    pub element_field: curios_wasm::FieldName,
    /// Of a version that handed its payload on, the version it handed it to.
    pub newer_field: curios_wasm::FieldName,
    /// Of a version that handed its payload on, how many newer versions its reads have gone on to since. At the list's length it takes a payload of its own.
    pub reads_field: curios_wasm::FieldName,
}

impl VersionData {
    /// The shortest list an update answers a version of. The copy of a shorter one has a bound, and costs about what a version would. The figure is settled by no sitting yet: the bench's `list_version_measurements` reads where the two cost alike.
    pub const SHORTEST: i32 = 32;

    /// `field` of the version in `of`.
    pub fn read(
        &self,
        of: &curios_wasm::LocalName,
        field: &curios_wasm::FieldName,
    ) -> Vec<curios_wasm::Instr> {
        vec![get(of), field_get(&self.type_name, field)]
    }

    /// `value` put in `field` of the version in `of`.
    pub fn write(
        &self,
        of: &curios_wasm::LocalName,
        field: &curios_wasm::FieldName,
        value: Vec<curios_wasm::Instr>,
    ) -> Vec<curios_wasm::Instr> {
        wasm![get(of), value, field_set(&self.type_name, field)]
    }
}

impl RopeData {
    /// Whether the rope in `of` is of `shape`, an i32 on the stack.
    pub fn is(&self, of: &curios_wasm::LocalName, shape: Shape) -> Vec<curios_wasm::Instr> {
        vec![
            get(of),
            field_get(&self.base, &self.tag_field),
            shape.tag(),
            curios_wasm::Instr::I32Eq,
        ]
    }
}

/// The name bundle for the boxed form a `Nat` or `Int` outside the i31 takes: the `$big` struct, the `$words` array holding its magnitude, and the struct's two fields — one handle for the big-number helpers and the literal materialization to share.
#[derive(Debug, Clone)]
pub struct BigData {
    pub big: curios_wasm::TypeName,
    pub words: curios_wasm::TypeName,
    pub sign_field: curios_wasm::FieldName,
    pub limbs_field: curios_wasm::FieldName,
}

#[derive(Debug, Clone)]
pub struct ClsrData<'a> {
    /// This closure's slot in its arity's dispatch table — the value its environment's special field holds. 1-based: slot 0 stays null, so a zeroed code field dispatches into the null entry and traps rather than into a body.
    index: i32,
    func_name: curios_wasm::FuncName,
    envr_type: curios_wasm::TypeName,
    fields: Vec<(&'a EmissionValueName, curios_wasm::FieldName)>,
    params: HashMap<&'a EmissionValueName, curios_wasm::LocalName>,
    resume: &'a EmissionBlockName,
}

/// The names one arity's heap calls dispatch through: its heap table, and the adapter that table holds for every closure whose function has no twin.
#[derive(Debug, Clone)]
struct HeapData {
    table: curios_wasm::TableName,
    adapter: curios_wasm::FuncName,
}

/// Each closure's slot in its arity's dispatch table, in the module's ordered closure walk: the order each arity's element segment lists its bodies in, so the indices are reproducible. The count is per arity because each arity dispatches through its own typed table, and 1-based because slot 0 stays null.
fn clsr_indices(module: &EmissionModule) -> Vec<i32> {
    let mut next_index = BTreeMap::<usize, i32>::new();
    module
        .clsrs()
        .iter()
        .map(|(_, clsr)| {
            let index = next_index.entry(clsr.params.len()).or_insert(0);
            *index += 1;
            *index
        })
        .collect()
}

/// The Wasm functions the emitter makes of the CPS function `function` of `source`, where it makes them: the function its body is written as, then, where the function escapes as a closure, the one a call of the closure enters and the one a heap call of it enters. Named by the rule the emitter names them by, so a reader finds a function's code in the module by looking each up, and never by reading a name.
pub fn emitted_functions(
    source: &curios_cps::Module,
    function: curios_cps::FunctionId,
) -> [curios_wasm::FuncName; 3] {
    let hint = source
        .function(function)
        .expect("a function the emitter makes is live")
        .debug_name
        .as_deref();
    let body = EmissionFunctionName::from(emitted_name(
        function,
        hint,
        source.entry() == Some(function),
    ));
    let closure = EmissionClosureName::from(emitted_name(function, hint, false));

    [
        body_name(&body),
        closure_body_name(&closure),
        heap_entry_name(&closure),
    ]
    .map(curios_wasm::FuncName::from)
}

/// The Wasm function the emission function `name` is written as. The prefix keeps an emitted function's name apart from a helper's.
fn body_name(name: &EmissionFunctionName) -> String {
    format!("func/{name}")
}

/// The Wasm function a call of the closure `name` enters.
fn closure_body_name(name: &EmissionClosureName) -> String {
    format!("clsr/{name}")
}

/// The Wasm function a heap call of the closure `name` enters.
fn heap_entry_name(name: &EmissionClosureName) -> String {
    format!("heap/{name}")
}

impl<'a> ClsrData<'a> {
    pub fn new(clsr_name: &'a EmissionClosureName, clsr: &'a EmissionClosure, index: i32) -> Self {
        Self::named(clsr_name, clsr, index, closure_body_name(clsr_name))
    }

    /// The heap entry `heap` of the closure `clsr_name`, at the closure's `index`: it reads the closure's own environment, so it shares the closure's environment type and fields.
    pub fn heap(clsr_name: &'a EmissionClosureName, heap: &'a EmissionClosure, index: i32) -> Self {
        Self::named(clsr_name, heap, index, heap_entry_name(clsr_name))
    }

    fn named(
        clsr_name: &'a EmissionClosureName,
        clsr: &'a EmissionClosure,
        index: i32,
        func_name: String,
    ) -> Self {
        Self {
            index,
            func_name: curios_wasm::FuncName::from(func_name),
            envr_type: curios_wasm::TypeName::from(format!("envr/{}", clsr_name)),
            fields: clsr
                .fields
                .iter()
                .map(|field| {
                    (
                        &field.name,
                        curios_wasm::FieldName::from(format!("${}", field.name)),
                    )
                })
                .collect(),
            params: clsr
                .params
                .iter()
                .map(|param| {
                    (
                        &param.name,
                        curios_wasm::LocalName::from(format!("${}", param.name)),
                    )
                })
                .collect(),
            resume: &clsr.resume,
        }
    }

    pub fn index(&self) -> i32 {
        self.index
    }

    pub fn func_name(&self) -> curios_wasm::FuncName {
        self.func_name.clone()
    }

    pub fn envr_type(&self) -> curios_wasm::TypeName {
        self.envr_type.clone()
    }

    pub fn fields(&self) -> impl Iterator<Item = curios_wasm::FieldName> {
        self.fields.iter().map(|(_, field_name)| field_name.clone())
    }

    /// The value each field holds, in environment order: the captured value's own name, which the representation decided a carrier for.
    pub fn field_values(&self) -> impl Iterator<Item = &'a EmissionValueName> + '_ {
        self.fields.iter().map(|(value_name, _)| *value_name)
    }

    pub fn find_field(&self, value_name: &EmissionValueName) -> Option<FieldData> {
        self.fields
            .iter()
            .find_map(|(field_name, mapped_field_name)| {
                (value_name == *field_name).then_some(mapped_field_name)
            })
            .cloned()
            .map(|field_name| FieldData::new(self.envr_type(), field_name))
    }

    pub fn params(&self) -> HashMap<&'a EmissionValueName, curios_wasm::LocalName> {
        self.params.clone()
    }

    pub fn find_param(&self, value_name: &EmissionValueName) -> Option<curios_wasm::LocalName> {
        self.params.get(value_name).cloned()
    }

    pub fn arity(&self) -> usize {
        self.params.len()
    }

    pub fn is_resume(&self, block_name: &EmissionBlockName) -> bool {
        self.resume == block_name
    }
}

/// What one position of a function's type holds: a reference, or a register at its carrier.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Position {
    Reference,
    Word,
    Length,
    Float,
    /// A closure of this arity, declared at the arity's environment type.
    Closure(usize),
}

impl Position {
    /// The position a value takes: its register's where the representation holds it at `carrier`, a closure's where it is one of the arity `closure` states, and a reference otherwise.
    pub fn of(carrier: Option<curios_cps::Repr>, closure: Option<usize>) -> Self {
        match (carrier, closure) {
            (Some(curios_cps::Repr::Nat), _) => Self::Word,
            (Some(curios_cps::Repr::Length), _) => Self::Length,
            (Some(curios_cps::Repr::Flt), _) => Self::Float,
            (Some(other), _) => {
                panic!("a register holds a word, a length or a float, never {other:?}")
            }
            (None, Some(arity)) => Self::Closure(arity),
            (None, None) => Self::Reference,
        }
    }

    /// The register carrier this position holds, or `None` for a reference.
    pub fn carrier(self) -> Option<curios_cps::Repr> {
        match self {
            Self::Reference | Self::Closure(_) => None,
            Self::Word => Some(curios_cps::Repr::Nat),
            Self::Length => Some(curios_cps::Repr::Length),
            Self::Float => Some(curios_cps::Repr::Flt),
        }
    }

    /// The wasm type a value in this position is declared at. A reference admits null, as every reference position a value crosses does.
    pub fn val_type(self, table: &Table) -> curios_wasm::ValType {
        match self {
            Self::Reference => Table::top_type(true),
            Self::Word | Self::Length => curios_wasm::ValType::Num(curios_wasm::NumType::I32),
            Self::Float => curios_wasm::ValType::Num(curios_wasm::NumType::F64),
            Self::Closure(arity) => concrete_val(table.find_envr_type(arity), true),
        }
    }

    /// How a value is loaded to cross into this position.
    pub fn load_as(self, table: &Table) -> LoadAs {
        match self {
            Self::Reference => LoadAs::Null,
            Self::Word | Self::Length | Self::Float => {
                LoadAs::of(&self.carrier().expect("a register position has a carrier"))
            }
            Self::Closure(arity) => LoadAs::ConcreteOrNull(table.find_envr_type(arity)),
        }
    }

    fn spelling(self) -> String {
        match self {
            Self::Reference => "r".to_string(),
            Self::Word => "i".to_string(),
            Self::Length => "u".to_string(),
            Self::Float => "f".to_string(),
            Self::Closure(arity) => format!("c{arity}"),
        }
    }
}

/// A function's type: what each parameter and each result is held at.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Signature {
    pub params: Vec<Position>,
    pub results: Vec<Position>,
}

impl Signature {
    /// `func`'s type: a parameter is held as the representation decided its value is — in a register `raw` holds, or at the environment type of the closures `closures` knows it holds — and a result as the function hands it back.
    fn of(
        func: &EmissionFunction,
        raw: &HashMap<EmissionValueName, curios_cps::Repr>,
        closures: &HashMap<EmissionValueName, usize>,
    ) -> Self {
        Self {
            params: func
                .params
                .iter()
                .map(|param| {
                    Position::of(
                        raw.get(&param.name).copied(),
                        closures.get(&param.name).copied(),
                    )
                })
                .collect(),
            results: func
                .results
                .iter()
                .map(|&carrier| Position::of(carrier, None))
                .collect(),
        }
    }

    /// The emitted name of this type. A type all of references is `func/{parameters}` with one result and `func/{parameters}/{results}` with several; any other spells each position, `r` for a reference, `i` for a word, `u` for a length, `f` for a float and `c` with its arity for a closure, and `0` for none.
    ///
    /// What produces several results is `curios-cps`'s return protocol, which hands a class of functions back the leading fields of the construction they would otherwise allocate, and what produces a register position is its representation analysis; both are decided per tail-call class, because `return_call` requires a callee's results to match its caller's exactly. Closure supertypes are keyed separately, on arity alone, and stay uniform and single-result — which is why both decisions exclude any function that escapes.
    fn name(&self) -> curios_wasm::TypeName {
        let uniform = self
            .params
            .iter()
            .chain(&self.results)
            .all(|position| *position == Position::Reference);
        let spelled = |positions: &[Position]| match positions.is_empty() {
            true => "0".to_string(),
            false => positions
                .iter()
                .map(|position| position.spelling())
                .collect(),
        };
        curios_wasm::TypeName::from(match (uniform, self.results.len()) {
            (true, 1) => format!("func/{}", self.params.len()),
            (true, results) => format!("func/{}/{}", self.params.len(), results),
            (false, _) => format!("func/{}/{}", spelled(&self.params), spelled(&self.results)),
        })
    }
}

#[derive(Debug, Clone)]
pub struct FuncData<'a> {
    func_name: curios_wasm::FuncName,
    params: HashMap<&'a EmissionValueName, curios_wasm::LocalName>,
    signature: Signature,
    resume: &'a EmissionBlockName,
}

impl<'a> FuncData<'a> {
    pub fn new(
        func_name: &'a EmissionFunctionName,
        func: &'a EmissionFunction,
        raw: &HashMap<EmissionValueName, curios_cps::Repr>,
        closures: &HashMap<EmissionValueName, usize>,
    ) -> Self {
        Self {
            signature: Signature::of(func, raw, closures),
            func_name: curios_wasm::FuncName::from(body_name(func_name)),
            params: func
                .params
                .iter()
                .map(|param| {
                    (
                        &param.name,
                        curios_wasm::LocalName::from(format!("${}", param.name)),
                    )
                })
                .collect(),
            resume: &func.resume,
        }
    }

    pub fn func_name(&self) -> curios_wasm::FuncName {
        self.func_name.clone()
    }

    /// What each parameter and each result of this function is held at.
    pub fn signature(&self) -> &Signature {
        &self.signature
    }

    pub fn params(&self) -> HashMap<&'a EmissionValueName, curios_wasm::LocalName> {
        self.params.clone()
    }

    pub fn find_param(&self, value_name: &EmissionValueName) -> Option<curios_wasm::LocalName> {
        self.params.get(value_name).cloned()
    }

    pub fn is_resume(&self, block_name: &EmissionBlockName) -> bool {
        self.resume == block_name
    }
}

/// The arity of the tuple `data` builds, where it builds one.
fn built_tuple_arity(data: &EmissionData) -> Option<usize> {
    match data {
        EmissionData::Tuple(fields) => Some(fields.len()),
        _ => None,
    }
}

/// Note into `arities` the arity of every tuple `region` and the blocks nested in it build.
fn note_built_tuple_arities(region: &EmissionBody, arities: &mut BTreeSet<usize>) {
    for (_, value) in region.values() {
        if let EmissionValue::Pure(data) = value {
            arities.extend(built_tuple_arity(data));
        }
    }
    for (_, block) in region.blocks() {
        note_built_tuple_arities(&block.region, arities);
    }
}

#[derive(Debug)]
pub struct Table<'a> {
    special_field: curios_wasm::FieldName,
    special_local: curios_wasm::LocalName,
    special_label: curios_wasm::LabelName,
    clsr_tables: BTreeMap<usize, curios_wasm::TableName>,
    /// One heap table for each arity some heap call calls a closure at, beside that arity's closure table and indexed alike.
    heap_tables: BTreeMap<usize, HeapData>,
    flt_type: curios_wasm::TypeName,
    big_type: curios_wasm::TypeName,
    words_type: curios_wasm::TypeName,
    longs_type: curios_wasm::TypeName,
    floats_type: curios_wasm::TypeName,
    bytes_rope_type: curios_wasm::TypeName,
    list_rope_type: curios_wasm::TypeName,
    bytes_type: curios_wasm::TypeName,
    elems_type: curios_wasm::TypeName,
    bytes_rope_leaf_type: curios_wasm::TypeName,
    bytes_rope_node_type: curios_wasm::TypeName,
    bytes_rope_view_type: curios_wasm::TypeName,
    list_rope_leaf_type: curios_wasm::TypeName,
    list_rope_node_type: curios_wasm::TypeName,
    list_rope_view_type: curios_wasm::TypeName,
    bytes_rope_enter_type: curios_wasm::TypeName,
    list_rope_enter_type: curios_wasm::TypeName,
    bytes_rope_enter_or_null_type: curios_wasm::TypeName,
    list_rope_enter_or_null_type: curios_wasm::TypeName,
    rope_room_type: curios_wasm::TypeName,
    cell_type: curios_wasm::TypeName,
    box_type: curios_wasm::TypeName,

    panic: OnceCell<curios_wasm::FuncName>,
    // The helper of each refusal the code reaches, minted lazily: a module declares the refusals its code can reach and no others, a cycle's once for each member it names.
    refuse: RefCell<BTreeMap<curios_cps::Panic, curios_wasm::FuncName>>,
    // The names of the computed members, which a cycle's sentence states.
    members: &'a [String],
    // One slot per big-number helper, in `BigHelper::ALL`'s order, minted lazily like `refuse`: a module declares the helpers its code and its other helpers reach and no others.
    big: [OnceCell<curios_wasm::FuncName>; BigHelper::ALL.len()],
    // One slot per float helper, in `FltHelper::ALL`'s order, minted lazily like `big`.
    flt: [OnceCell<curios_wasm::FuncName>; FltHelper::ALL.len()],
    // The shared rope helpers, minted lazily: the first call site recorded during emission names the function, and the module emitter then adds exactly the recorded set after the program's own functions (see `emit_rope_funcs`).
    bytes_force: OnceCell<curios_wasm::FuncName>,
    list_force: OnceCell<curios_wasm::FuncName>,
    bytes_exact: OnceCell<curios_wasm::FuncName>,
    list_exact: OnceCell<curios_wasm::FuncName>,
    list_set: OnceCell<curios_wasm::FuncName>,
    list_overwrite: OnceCell<curios_wasm::FuncName>,
    list_bytes_force: OnceCell<curios_wasm::FuncName>,
    list_empty: OnceCell<curios_wasm::GlobalName>,
    frames_used: OnceCell<curios_wasm::GlobalName>,
    bytes_embed: OnceCell<curios_wasm::FuncName>,
    bytes_box: OnceCell<curios_wasm::FuncName>,
    bytes_norm: OnceCell<curios_wasm::FuncName>,
    bytes_push: OnceCell<curios_wasm::FuncName>,
    bytes_join: OnceCell<curios_wasm::FuncName>,
    list_embed: OnceCell<curios_wasm::FuncName>,
    /// The scalar leaves whose list crosses to a host, each through `$list/<leaf>/to_<payload>`.
    scalars_forces: RefCell<Vec<ScalarLeaf>>,
    /// The scalar leaves whose list a host answers, each through `$list/<leaf>/of_<payload>`.
    scalars_embeds: RefCell<Vec<ScalarLeaf>>,
    list_bytes_embed: OnceCell<curios_wasm::FuncName>,
    bytes_slice: OnceCell<curios_wasm::FuncName>,
    list_slice: OnceCell<curios_wasm::FuncName>,
    bytes_read: OnceCell<curios_wasm::FuncName>,
    list_read: OnceCell<curios_wasm::FuncName>,
    bytes_resolve: OnceCell<curios_wasm::FuncName>,
    list_resolve: OnceCell<curios_wasm::FuncName>,
    bytes_eql: OnceCell<curios_wasm::FuncName>,
    bytes_replicate: OnceCell<curios_wasm::FuncName>,
    list_map: OnceCell<curios_wasm::FuncName>,
    // The foreign functions the emitted code calls, keyed by the minted internal name (see `host_func`). Lazy used-tracking: the first call-site reference during emission records the function's row, and `emit_sys_imports` then declares exactly the recorded set (in minted-name order — wasmtime links by name, so import order is cosmetic).
    host_funcs: RefCell<BTreeMap<String, Arc<ForeignFunction>>>,
    /// One final struct type for each arity the module builds a tuple at, and the unit a host call resumes with: every tuple a read can meet was built at one of them, since nothing outside the module builds one, and a read tries, of those wide enough to hold its field, the ones that may reach it ([`Table::tuple_widths`]).
    tuple_types: BTreeMap<usize, curios_wasm::TypeName>,
    /// One final struct type per nominal row, keyed by the row's identity rather than by an arity — which is what makes a row read an exact cast and gives Binaryen's closed-world passes distinct types to refine. Widths come from the CPS module's own row table, so a row whose constructions were all optimized away still declares its type (harmless, and a projection can outlive its constructions).
    row_types: BTreeMap<curios_cps::RowId, (curios_wasm::TypeName, Vec<curios_cps::Slot>)>,
    /// The slots of each row some rebuild writes, declared mutable.
    rebuilt: &'a BTreeMap<curios_cps::RowId, BTreeSet<usize>>,
    envr_types: BTreeMap<usize, curios_wasm::TypeName>,
    clsr_types: BTreeMap<usize, curios_wasm::TypeName>,
    /// Keyed by what a wasm function type actually is — what each parameter and each result is held at — rather than by parameter count alone, so two functions of the same arity delivering different result shapes, or holding a position in different carriers, cannot collide on one type. The closure supertypes below stay keyed by arity, because a function reached through one is invoked at the uniform shape whatever its own type says.
    func_types: BTreeMap<Signature, curios_wasm::TypeName>,
    // No accessor iterates `consts`, `clsrs` or `funcs`: they are `HashMap`s, so iteration order varies per process, and every consumer here emits into the module — where order is load-bearing for a reproducible build. A consumer walks `EmissionModule`'s own ordered sequence and resolves each name through these indices instead, which is what `curios-common`'s `name!` means by carrying an explicit sequence where the order matters.
    consts: HashMap<&'a EmissionValueName, curios_wasm::GlobalName>,
    /// The scalar consts a register can hold, each with its carrier and the instruction that is its value there: a `Flt` and a small `Nat`. Hoisting renames a literal to its const whatever reads it, so a register read would otherwise take the global back out of its box.
    const_registers: HashMap<&'a EmissionValueName, (curios_cps::Repr, curios_wasm::Instr)>,
    clsrs: HashMap<&'a EmissionClosureName, ClsrData<'a>>,
    /// The heap entries, each under its closure's name, at its closure's index and environment.
    heap_clsrs: HashMap<&'a EmissionClosureName, ClsrData<'a>>,
    funcs: HashMap<&'a EmissionFunctionName, FuncData<'a>>,
    /// The values the representation analysis decided to hold in a register, and at which carrier. A name absent here is held behind a reference, as a name codegen mints is unless structurization recorded a register for it ([`EmissionModule::minted_registers`]).
    raw: &'a HashMap<EmissionValueName, curios_cps::Repr>,
    /// The values the representation analysis knows hold closures of one arity, and that arity: each declared at its arity's environment type.
    closures: &'a HashMap<EmissionValueName, usize>,
    /// The values a tuple read takes apart whose widths the representation analysis knows, each with every width that may reach it.
    tuples: &'a HashMap<EmissionValueName, BTreeSet<usize>>,
    /// The differences that never stop at zero.
    exact: &'a HashSet<EmissionValueName>,
    /// The values a closure construction binds, in a body or hoisted, with the closure each builds: each declared at that closure's own environment type.
    constructed: HashMap<&'a EmissionValueName, &'a EmissionClosureName>,
    /// The values a `Nat` or an `Int` literal binds, in a body or hoisted, with the literal.
    literals: HashMap<&'a EmissionValueName, &'a EmissionData>,
}

impl<'a> Table<'a> {
    pub fn new(
        module: &'a EmissionModule,
        raw: &'a HashMap<EmissionValueName, curios_cps::Repr>,
        closures: &'a HashMap<EmissionValueName, usize>,
        tuples: &'a HashMap<EmissionValueName, BTreeSet<usize>>,
        exact: &'a HashSet<EmissionValueName>,
    ) -> Self {
        Self {
            raw,
            closures,
            tuples,
            exact,
            constructed: module.closure_constructions(),
            literals: module.number_literals(),
            special_field: curios_wasm::FieldName::from("!"),
            special_local: curios_wasm::LocalName::from("!"),
            special_label: curios_wasm::LabelName::from("!"),
            clsr_tables: module
                .clsr_arities()
                .into_iter()
                .map(|arity| {
                    (
                        arity,
                        curios_wasm::TableName::from(format!("clsr/{}", arity)),
                    )
                })
                .collect(),
            heap_tables: module
                .heap_arities()
                .into_iter()
                .map(|arity| {
                    (
                        arity,
                        HeapData {
                            table: curios_wasm::TableName::from(format!("heap/{}", arity)),
                            adapter: curios_wasm::FuncName::from(format!("heap/adapter/{}", arity)),
                        },
                    )
                })
                .collect(),
            flt_type: curios_wasm::TypeName::from("flt"),
            big_type: curios_wasm::TypeName::from("big"),
            words_type: curios_wasm::TypeName::from("words"),
            longs_type: curios_wasm::TypeName::from("longs"),
            floats_type: curios_wasm::TypeName::from("floats"),
            bytes_rope_type: curios_wasm::TypeName::from("rope/bytes"),
            list_rope_type: curios_wasm::TypeName::from("rope/list"),
            bytes_type: curios_wasm::TypeName::from("bytes"),
            elems_type: curios_wasm::TypeName::from("elems"),
            bytes_rope_leaf_type: curios_wasm::TypeName::from("rope/bytes/leaf"),
            bytes_rope_node_type: curios_wasm::TypeName::from("rope/bytes/node"),
            bytes_rope_view_type: curios_wasm::TypeName::from("rope/bytes/view"),
            list_rope_leaf_type: curios_wasm::TypeName::from("rope/list/leaf"),
            list_rope_node_type: curios_wasm::TypeName::from("rope/list/node"),
            list_rope_view_type: curios_wasm::TypeName::from("rope/list/view"),
            bytes_rope_enter_type: curios_wasm::TypeName::from("rope/bytes/enter"),
            list_rope_enter_type: curios_wasm::TypeName::from("rope/list/enter"),
            bytes_rope_enter_or_null_type: curios_wasm::TypeName::from("rope/bytes/enter_or_null"),
            list_rope_enter_or_null_type: curios_wasm::TypeName::from("rope/list/enter_or_null"),
            rope_room_type: curios_wasm::TypeName::from("rope/room"),
            cell_type: curios_wasm::TypeName::from("cell"),
            box_type: curios_wasm::TypeName::from("box"),
            panic: OnceCell::new(),
            refuse: Default::default(),
            members: module.members(),
            big: Default::default(),
            flt: Default::default(),
            bytes_force: OnceCell::new(),
            list_force: OnceCell::new(),
            bytes_exact: OnceCell::new(),
            list_exact: OnceCell::new(),
            list_set: OnceCell::new(),
            list_overwrite: OnceCell::new(),
            list_bytes_force: OnceCell::new(),
            list_empty: OnceCell::new(),
            frames_used: OnceCell::new(),
            bytes_embed: OnceCell::new(),
            bytes_box: OnceCell::new(),
            bytes_norm: OnceCell::new(),
            bytes_push: OnceCell::new(),
            bytes_join: OnceCell::new(),
            list_embed: OnceCell::new(),
            scalars_forces: RefCell::new(Vec::new()),
            scalars_embeds: RefCell::new(Vec::new()),
            list_bytes_embed: OnceCell::new(),
            bytes_slice: OnceCell::new(),
            list_slice: OnceCell::new(),
            bytes_read: OnceCell::new(),
            list_read: OnceCell::new(),
            bytes_resolve: OnceCell::new(),
            list_resolve: OnceCell::new(),
            bytes_eql: OnceCell::new(),
            bytes_replicate: OnceCell::new(),
            list_map: OnceCell::new(),
            host_funcs: RefCell::new(BTreeMap::new()),
            rebuilt: module.rebuilt(),
            row_types: module
                .rows()
                .iter()
                .map(|(row, definition)| {
                    let spelled = match &definition.debug_name {
                        Some(hint) => format!("row/{}${hint}", row.index()),
                        None => format!("row/{}", row.index()),
                    };
                    (
                        *row,
                        (
                            curios_wasm::TypeName::from(spelled),
                            definition.slots.clone(),
                        ),
                    )
                })
                .collect(),
            tuple_types: {
                let mut arities = BTreeSet::new();
                arities.extend(
                    module
                        .consts()
                        .iter()
                        .filter_map(|(_, data)| built_tuple_arity(data)),
                );
                for (_, clsr) in module.clsrs() {
                    note_built_tuple_arities(&clsr.region, &mut arities);
                }
                for (_, func) in module.funcs() {
                    note_built_tuple_arities(&func.region, &mut arities);
                }

                arities
                    .into_iter()
                    .map(|arity| {
                        (
                            arity,
                            curios_wasm::TypeName::from(format!("tuple/{}", arity)),
                        )
                    })
                    .collect()
            },
            envr_types: module
                .clsr_arities()
                .into_iter()
                .map(|arity| {
                    (
                        arity,
                        curios_wasm::TypeName::from(format!("envr/{}", arity)),
                    )
                })
                .collect(),
            clsr_types: module
                .clsr_arities()
                .into_iter()
                .map(|arity| {
                    (
                        arity,
                        curios_wasm::TypeName::from(format!("clsr/{}", arity)),
                    )
                })
                .collect(),
            func_types: module
                .funcs()
                .iter()
                .map(|(_, func)| Signature::of(func, raw, closures))
                .map(|signature| {
                    let name = signature.name();
                    (signature, name)
                })
                .collect(),
            consts: module
                .consts()
                .iter()
                .map(|(const_name, _)| {
                    (
                        const_name,
                        curios_wasm::GlobalName::from(const_name.as_string()),
                    )
                })
                .collect(),
            const_registers: module
                .consts()
                .iter()
                .filter_map(|(const_name, data)| {
                    let register = match data {
                        &EmissionData::Flt(value) => (
                            curios_cps::Repr::Flt,
                            curios_wasm::Instr::F64Const { value },
                        ),
                        EmissionData::Nat(value) if curios_cps::nat_is_small(value) => (
                            curios_cps::Repr::Nat,
                            curios_wasm::Instr::I32Const {
                                value: u32::try_from(value).expect("a small `Nat` is a word")
                                    as i32,
                            },
                        ),
                        _ => return None,
                    };
                    Some((const_name, register))
                })
                .collect(),
            // Table indices come from the module's ordered closure walk ([`clsr_indices`]), never from this map's iteration.
            clsrs: module
                .clsrs()
                .iter()
                .zip(clsr_indices(module))
                .map(|((clsr_name, clsr), index)| {
                    (clsr_name, ClsrData::new(clsr_name, clsr, index))
                })
                .collect(),
            // A heap entry sits at its closure's index in the heap table, so a heap call dispatches on the index the closure carries.
            heap_clsrs: {
                let indices: HashMap<&EmissionClosureName, i32> = module
                    .clsrs()
                    .iter()
                    .map(|(clsr_name, _)| clsr_name)
                    .zip(clsr_indices(module))
                    .collect();
                module
                    .heap_clsrs()
                    .iter()
                    .map(|(clsr_name, heap)| {
                        (
                            clsr_name,
                            ClsrData::heap(clsr_name, heap, indices[clsr_name]),
                        )
                    })
                    .collect()
            },
            funcs: module
                .funcs()
                .iter()
                .map(|(func_name, func)| (func_name, FuncData::new(func_name, func, raw, closures)))
                .collect(),
        }
    }

    pub fn special_field(&self) -> curios_wasm::FieldName {
        self.special_field.clone()
    }

    pub fn special_local(&self) -> curios_wasm::LocalName {
        self.special_local.clone()
    }

    pub fn special_label(&self) -> curios_wasm::LabelName {
        self.special_label.clone()
    }

    /// The dispatch table holding every closure body of `arity`, indexed by [`ClsrData::index`]. Typed `(ref null $clsr/{arity})` rather than `funcref`, so a `call_indirect` expecting that type is statically known to match and the engine emits no runtime signature check at all.
    pub fn clsr_table(&self, arity: usize) -> curios_wasm::TableName {
        self.clsr_tables
            .get(&arity)
            .unwrap_or_else(|| panic!("`Table` lacks closure table for arity `{}`", arity))
            .clone()
    }

    /// The heap table for closures of `arity`, indexed as its closure table is: each slot the heap entry of the closure at that slot, or the arity's adapter where the closure's function has no twin. Typed `(ref null $clsr/{arity + 1})`, the arguments then the continuation.
    pub fn heap_table(&self, arity: usize) -> curios_wasm::TableName {
        self.find_heap(arity).table.clone()
    }

    /// Every heap table, by the arity of the closures it dispatches.
    pub fn heap_tables(&self) -> impl Iterator<Item = (usize, curios_wasm::TableName)> + '_ {
        self.heap_tables
            .iter()
            .map(|(arity, heap)| (*arity, heap.table.clone()))
    }

    /// The heap entry of the closure `clsr_name`, where its function has a twin.
    pub fn find_heap_clsr(&self, clsr_name: &EmissionClosureName) -> Option<&ClsrData<'a>> {
        self.heap_clsrs.get(clsr_name)
    }

    /// The heap entry every closure of `arity` whose function has no twin shares: it calls the closure natively and hands the answer to the continuation.
    pub fn heap_adapter(&self, arity: usize) -> curios_wasm::FuncName {
        self.find_heap(arity).adapter.clone()
    }

    fn find_heap(&self, arity: usize) -> &HeapData {
        self.heap_tables
            .get(&arity)
            .unwrap_or_else(|| panic!("`Table` lacks a heap table for arity `{}`", arity))
    }

    pub fn top_type(is_nullable: bool) -> curios_wasm::ValType {
        curios_wasm::ValType::Ref(curios_wasm::RefType {
            is_nullable,
            heap_type: curios_wasm::HeapType::Abstract(curios_wasm::AbsHeapType::Any),
        })
    }

    pub fn int_type() -> curios_wasm::RefType {
        curios_wasm::RefType {
            is_nullable: false,
            heap_type: curios_wasm::HeapType::Abstract(curios_wasm::AbsHeapType::I31),
        }
    }

    pub fn flt_type(&self) -> curios_wasm::TypeName {
        self.flt_type.clone()
    }

    /// The boxed form's name bundle.
    pub fn big(&self) -> BigData {
        BigData {
            big: self.big_type.clone(),
            words: self.words_type.clone(),
            sign_field: curios_wasm::FieldName::from("sign"),
            limbs_field: curios_wasm::FieldName::from("limbs"),
        }
    }

    /// The big-number helper `helper`, marked for emission by this first use — from the emitted code or from another helper's body, which is why the roster is emitted callers first.
    pub fn big_func(&self, helper: BigHelper) -> curios_wasm::FuncName {
        self.big[helper.slot()]
            .get_or_init(|| helper.func_name())
            .clone()
    }

    pub fn big_used(&self, helper: BigHelper) -> bool {
        self.big[helper.slot()].get().is_some()
    }

    /// The float helper `helper`, marked for emission by this first use.
    pub fn flt_func(&self, helper: FltHelper) -> curios_wasm::FuncName {
        self.flt[helper.slot()]
            .get_or_init(|| helper.func_name())
            .clone()
    }

    pub fn flt_used(&self, helper: FltHelper) -> bool {
        self.flt[helper.slot()].get().is_some()
    }

    pub fn list_rope_type(&self) -> curios_wasm::TypeName {
        self.list_rope_type.clone()
    }

    /// The wasm-level type a value of the given wire type crosses the host boundary as, in either direction: the carrier `WireType::carrier` states, a scalar as its raw number and a reference as the heap type of its payload, which admits null where the type is an option.
    ///
    /// **A scalar crosses as the number it is, both ways.** Going out, the call site narrows a `Nat` or `Int` through `LoadAs::WireNat`/`LoadAs::WireInt`, refusing past the wire, reads a `Bool` as its word and an `Flt` out of its box. Coming back, the guest boxes what the host answered (`Context::host_instrs`), because every box is a layout this crate defines: an `Flt`'s `$flt` struct, and a `Nat` or `Int` past the i31 the boxed magnitude. A host that minted either would be a second crate needing that layout, and one that could mint only the i31 would have to refuse a result past it.
    pub fn wire_type(&self, wire_type: &WireType) -> curios_wasm::ValType {
        match wire_type.carrier() {
            Carrier::I64 => curios_wasm::ValType::Num(curios_wasm::NumType::I64),
            Carrier::I32 => curios_wasm::ValType::Num(curios_wasm::NumType::I32),
            Carrier::F64 => curios_wasm::ValType::Num(curios_wasm::NumType::F64),
            Carrier::Bytes => concrete_val(self.bytes_type(), wire_type.admits_null()),
            // A list of scalars is one flat element per value, narrowed and boxed by the guest as a scalar is; a list of references is their flat payloads. An option of a scalar rides its element's list, null where it holds none.
            Carrier::Longs => concrete_val(self.longs_type(), wire_type.admits_null()),
            Carrier::Words => concrete_val(self.words_type.clone(), wire_type.admits_null()),
            Carrier::Floats => concrete_val(self.floats_type(), wire_type.admits_null()),
            Carrier::Elems => concrete_val(self.elems_type(), false),
            Carrier::Any => Table::top_type(true),
        }
    }

    pub fn bytes_type(&self) -> curios_wasm::TypeName {
        self.bytes_type.clone()
    }

    /// `$longs`, the flat payload a list of `Nat` or `Int` crosses the host boundary as.
    pub fn longs_type(&self) -> curios_wasm::TypeName {
        self.longs_type.clone()
    }

    /// `$floats`, the flat payload a list of `Flt` crosses the host boundary as.
    pub fn floats_type(&self) -> curios_wasm::TypeName {
        self.floats_type.clone()
    }

    /// The flat payload a list of the scalar `leaf` crosses the host boundary as: `$longs` for a `Nat` or `Int`, whose elements cross as a lone one does, `$words` for a `Bool` and `$floats` for an `Flt`.
    pub fn scalars_type(&self, leaf: ScalarLeaf) -> curios_wasm::TypeName {
        match leaf {
            ScalarLeaf::Nat | ScalarLeaf::Int => self.longs_type.clone(),
            ScalarLeaf::Bool => self.words_type.clone(),
            ScalarLeaf::Flt => self.floats_type.clone(),
        }
    }

    pub fn elems_type(&self) -> curios_wasm::TypeName {
        self.elems_type.clone()
    }

    /// The packed `Bytes` rope's name bundle.
    pub fn bytes_rope(&self) -> RopeData {
        RopeData {
            base: self.bytes_rope_type.clone(),
            enter: self.bytes_rope_enter_type.clone(),
            enter_or_null: self.bytes_rope_enter_or_null_type.clone(),
            leaf: self.bytes_rope_leaf_type.clone(),
            node: self.bytes_rope_node_type.clone(),
            view: self.bytes_rope_view_type.clone(),
            payload: self.bytes_type.clone(),
            room: self.rope_room_type.clone(),
            tag_field: curios_wasm::FieldName::from("tag"),
            len_field: curios_wasm::FieldName::from("len"),
            payload_field: curios_wasm::FieldName::from("bytes"),
            left_field: curios_wasm::FieldName::from("left"),
            right_field: curios_wasm::FieldName::from("right"),
            cache_field: curios_wasm::FieldName::from("cache"),
            room_field: curios_wasm::FieldName::from("room"),
            extent_field: curios_wasm::FieldName::from("extent"),
            base_field: curios_wasm::FieldName::from("base"),
            offset_field: curios_wasm::FieldName::from("offset"),
            version: None,
        }
    }

    /// The `List` rope's name bundle.
    pub fn list_rope(&self) -> RopeData {
        RopeData {
            base: self.list_rope_type.clone(),
            enter: self.list_rope_enter_type.clone(),
            enter_or_null: self.list_rope_enter_or_null_type.clone(),
            leaf: self.list_rope_leaf_type.clone(),
            node: self.list_rope_node_type.clone(),
            view: self.list_rope_view_type.clone(),
            payload: self.elems_type.clone(),
            room: self.rope_room_type.clone(),
            tag_field: curios_wasm::FieldName::from("tag"),
            len_field: curios_wasm::FieldName::from("len"),
            payload_field: curios_wasm::FieldName::from("elems"),
            left_field: curios_wasm::FieldName::from("left"),
            right_field: curios_wasm::FieldName::from("right"),
            cache_field: curios_wasm::FieldName::from("cache"),
            room_field: curios_wasm::FieldName::from("room"),
            extent_field: curios_wasm::FieldName::from("extent"),
            base_field: curios_wasm::FieldName::from("base"),
            offset_field: curios_wasm::FieldName::from("offset"),
            version: Some(Self::list_version()),
        }
    }

    /// What a list's version is made of beside [`list_rope`](Self::list_rope).
    pub fn list_version() -> VersionData {
        VersionData {
            type_name: curios_wasm::TypeName::from("rope/list/version"),
            payload_func: curios_wasm::FuncName::from("list/version/payload"),
            sealed_field: curios_wasm::FieldName::from("sealed"),
            behind_field: curios_wasm::FieldName::from("behind"),
            index_field: curios_wasm::FieldName::from("index"),
            element_field: curios_wasm::FieldName::from("element"),
            newer_field: curios_wasm::FieldName::from("newer"),
            reads_field: curios_wasm::FieldName::from("reads"),
        }
    }

    pub fn cell_type(&self) -> curios_wasm::TypeName {
        self.cell_type.clone()
    }

    pub fn box_type(&self) -> curios_wasm::TypeName {
        self.box_type.clone()
    }

    /// The internal binding name of a store-described host function. First use during emission records the function as live; [`host_funcs`](Self::host_funcs) hands the recorded set to `emit_sys_imports`.
    ///
    /// A row's identity is its import name (see [`ForeignFunction`]), which is chosen outside the emitter, so the minted name embeds it, after the namespace every row imports under, beneath the reserved `host/` row prefix — a foreign name can never collide with a runtime helper or with another minted row.
    pub fn host_func(&self, function: &Arc<ForeignFunction>) -> curios_wasm::FuncName {
        let func_name =
            curios_wasm::FuncName::from(format!("host/{}/{}", Namespace::Ffi, function.name()));

        self.host_funcs
            .borrow_mut()
            .entry(func_name.as_string())
            .or_insert_with(|| Arc::clone(function));

        func_name
    }

    /// The foreign functions the emitted code referenced, in minted-name order.
    pub fn host_funcs(&self) -> Vec<Arc<ForeignFunction>> {
        self.host_funcs.borrow().values().cloned().collect()
    }

    /// The `sys.panic` import: a byte string in, no return. Declared by every module, since every module refuses somewhere.
    pub fn panic_func(&self) -> curios_wasm::FuncName {
        self.panic
            .get_or_init(|| curios_wasm::FuncName::from("panic"))
            .clone()
    }

    /// The instruction sequence a refusal is: a call to the class's helper and the `unreachable` that keeps the block's type. Spelled once for the code emitter, the region context and the rope helpers alike.
    pub fn refuse_instrs(&self, panic: curios_cps::Panic) -> Vec<curios_wasm::Instr> {
        vec![
            curios_wasm::Instr::Call {
                func_name: self.refuse_func(panic),
            },
            curios_wasm::Instr::Unreachable,
        ]
    }

    /// The reference on the stack as a `target`, a null passing where `nullable`: one `ref.cast` to a final type, and for a rope base the test of each final shape the base holds. Every load at a heap type enters it here.
    pub fn enter(&self, target: &curios_wasm::TypeName, nullable: bool) -> curios_wasm::Instr {
        for rope in [self.bytes_rope(), self.list_rope()] {
            if *target == rope.base {
                return self.rope_entry(&rope, nullable);
            }
        }
        curios_wasm::Instr::RefCast {
            ref_type: curios_wasm::RefType {
                is_nullable: nullable,
                heap_type: curios_wasm::HeapType::Concrete(target.clone()),
            },
        }
    }

    /// The reference on the stack as `rope`'s base, by its final shape: a branch out on `leaf`, `node`, `view` or a list's `version`, and a refusal past them. Every object is a subtype of the non-final base, so a cast to the base is the engine's `is_subtype` call each time, where a test against a final shape is one inline comparison.
    fn rope_entry(&self, rope: &RopeData, admits_null: bool) -> curios_wasm::Instr {
        let label_name = curios_wasm::LabelName::from("rope_enter");
        let any = curios_wasm::RefType {
            is_nullable: true,
            heap_type: curios_wasm::HeapType::Abstract(curios_wasm::AbsHeapType::Any),
        };
        // A null passes the first test where it is admitted, a nullable target holding it.
        let mut instructions: Vec<_> = [&rope.leaf, &rope.node, &rope.view]
            .into_iter()
            .chain(rope.version.as_ref().map(|version| &version.type_name))
            .enumerate()
            .map(|(index, shape)| curios_wasm::Instr::BrOnCast {
                label_name: label_name.clone(),
                source_type: any.clone(),
                target_type: curios_wasm::RefType {
                    is_nullable: admits_null && index == 0,
                    heap_type: curios_wasm::HeapType::Concrete(shape.clone()),
                },
            })
            .collect();
        instructions.extend(self.refuse_instrs(curios_cps::Panic::Invariant));
        let block_type = match admits_null {
            true => rope.enter_or_null.clone(),
            false => rope.enter.clone(),
        };
        curios_wasm::Instr::Block {
            label_name,
            block_type: curios_wasm::BlockType::Concrete(block_type),
            instructions,
        }
    }

    /// A logical length or capacity computed unsigned in 64 bits, checked before it enters a 32-bit field or allocation. `wide` holds the producer once, so the guard neither repeats it nor lets its sum wrap.
    pub fn length_instrs(
        &self,
        producer: Vec<curios_wasm::Instr>,
        wide: &curios_wasm::LocalName,
    ) -> Vec<curios_wasm::Instr> {
        producer
            .into_iter()
            .chain([
                tee(wide),
                i64_const(u32::MAX.into()),
                curios_wasm::Instr::I64GtU,
                when(self.refuse_instrs(curios_cps::Panic::Capacity)),
                get(wide),
                curios_wasm::Instr::I32WrapI64,
            ])
            .collect()
    }

    /// Two represented lengths added exactly, then checked against the logical length bound before narrowing.
    pub fn length_sum_instrs(
        &self,
        lhs: Vec<curios_wasm::Instr>,
        rhs: Vec<curios_wasm::Instr>,
        wide: &curios_wasm::LocalName,
    ) -> Vec<curios_wasm::Instr> {
        self.length_instrs(
            lhs.into_iter()
                .chain([curios_wasm::Instr::I64ExtendI32U])
                .chain(rhs)
                .chain([
                    curios_wasm::Instr::I64ExtendI32U,
                    curios_wasm::Instr::I64Add,
                ])
                .collect(),
            wide,
        )
    }

    /// The name of a computed member, as a cycle's sentence states it.
    pub fn member(&self, member: curios_cps::MemberId) -> &str {
        &self.members[member.index()]
    }

    /// `$refuse/<class> () -> ()`: build the class's sentence from its data segment, hand it to `sys.panic`, and never return. First use marks it for emission, so nothing is allocated for a refusal until one fires.
    fn refuse_func(&self, panic: curios_cps::Panic) -> curios_wasm::FuncName {
        self.refuse
            .borrow_mut()
            .entry(panic)
            .or_insert_with(|| refuse_func_name(panic))
            .clone()
    }

    /// The refusals the emitted code referenced, in their classes' order and a cycle's members'. Read after every body that can refuse has been built — the rope helpers' included.
    pub fn refuse_funcs(&self) -> Vec<(curios_cps::Panic, curios_wasm::FuncName)> {
        self.refuse
            .borrow()
            .iter()
            .map(|(panic, name)| (*panic, name.clone()))
            .collect()
    }

    /// `$bytes/force (ref $rope/bytes) -> (ref $bytes)`: flatten a `Bytes` rope to its payload, memoizing in the entry node; the payload holds the run in its first `len` slots and may hold room past them. First use marks it for emission.
    pub fn bytes_force_func(&self) -> curios_wasm::FuncName {
        self.bytes_force
            .get_or_init(|| curios_wasm::FuncName::from("bytes/force"))
            .clone()
    }

    pub fn bytes_force_used(&self) -> bool {
        self.bytes_force.get().is_some()
    }

    /// `$bytes/write`, which `$bytes/force` calls and is emitted with it.
    pub fn bytes_write_func() -> curios_wasm::FuncName {
        curios_wasm::FuncName::from("bytes/write")
    }

    /// `$list/force (ref $rope/list) -> (ref $elems)`: the `List` mirror of [`bytes_force_func`](Self::bytes_force_func).
    pub fn list_force_func(&self) -> curios_wasm::FuncName {
        self.list_force
            .get_or_init(|| curios_wasm::FuncName::from("list/force"))
            .clone()
    }

    pub fn list_force_used(&self) -> bool {
        self.list_force.get().is_some()
    }

    /// `$list/write`, which `$list/force` calls and is emitted with it.
    pub fn list_write_func() -> curios_wasm::FuncName {
        curios_wasm::FuncName::from("list/write")
    }

    /// `$bytes/exact (ref $rope/bytes) -> (ref $bytes)`: a `Bytes` run as a payload exactly its length — the forced payload where its array is the run's, a copy of the run where it holds room past it. What leaves the rope as a flat array takes this: a leaf made of a forced payload, and a host operand.
    pub fn bytes_exact_func(&self) -> curios_wasm::FuncName {
        self.bytes_exact
            .get_or_init(|| curios_wasm::FuncName::from("bytes/exact"))
            .clone()
    }

    pub fn bytes_exact_used(&self) -> bool {
        self.bytes_exact.get().is_some()
    }

    /// `$list/exact (ref $rope/list) -> (ref $elems)`: the `List` mirror of [`bytes_exact_func`](Self::bytes_exact_func).
    pub fn list_exact_func(&self) -> curios_wasm::FuncName {
        self.list_exact
            .get_or_init(|| curios_wasm::FuncName::from("list/exact"))
            .clone()
    }

    pub fn list_exact_used(&self) -> bool {
        self.list_exact.get().is_some()
    }

    /// `$list/set (ref $rope/list, i32, ref null any, i32) -> (ref $rope/list)`: the list with one element written, trapping past its end, the one handed in reading as it did. The last operand is 1 where the rebuild in place proved nothing else holds that one.
    pub fn list_set_func(&self) -> curios_wasm::FuncName {
        self.list_set
            .get_or_init(|| curios_wasm::FuncName::from("list/set"))
            .clone()
    }

    pub fn list_set_used(&self) -> bool {
        self.list_set.get().is_some()
    }

    /// `$list/overwrite (ref $rope/list, i32, ref null any) -> (ref $rope/list)`: a list nothing else holds with one element written, a leaf into its own payload and anything else through [`list_set_func`](Self::list_set_func).
    pub fn list_overwrite_func(&self) -> curios_wasm::FuncName {
        self.list_overwrite
            .get_or_init(|| curios_wasm::FuncName::from("list/overwrite"))
            .clone()
    }

    pub fn list_overwrite_used(&self) -> bool {
        self.list_overwrite.get().is_some()
    }

    /// `$list/bytes/force (ref $rope/list) -> (ref $elems)`: force a `List(Bytes)` host argument *deeply* — the outer rope to a fresh payload whose every element is itself forced to `$bytes`, the element shape the host lifts.
    pub fn list_bytes_force_func(&self) -> curios_wasm::FuncName {
        self.list_bytes_force
            .get_or_init(|| curios_wasm::FuncName::from("list/bytes/force"))
            .clone()
    }

    pub fn list_bytes_force_used(&self) -> bool {
        self.list_bytes_force.get().is_some()
    }

    /// `$list/empty`, one empty list every host answer of `none` enters the guest as, so an option a host answers empty allocates nothing.
    pub fn list_empty_global(&self) -> curios_wasm::GlobalName {
        self.list_empty
            .get_or_init(|| curios_wasm::GlobalName::from("list/empty"))
            .clone()
    }

    pub fn list_empty_used(&self) -> bool {
        self.list_empty.get().is_some()
    }

    /// `$frames/used`, the weight the native frames of guarded calls hold at once, against [`curios_cps::FRAME_BUDGET`].
    pub fn frames_used_global(&self) -> curios_wasm::GlobalName {
        self.frames_used
            .get_or_init(|| curios_wasm::GlobalName::from("frames/used"))
            .clone()
    }

    pub fn frames_used_reached(&self) -> bool {
        self.frames_used.get().is_some()
    }

    /// `$bytes/embed (ref $bytes) -> (ref $rope/bytes)`: embed a host-built flat payload into a fresh leaf on re-entry.
    pub fn bytes_embed_func(&self) -> curios_wasm::FuncName {
        self.bytes_embed
            .get_or_init(|| curios_wasm::FuncName::from("bytes/embed"))
            .clone()
    }

    pub fn bytes_embed_used(&self) -> bool {
        self.bytes_embed.get().is_some()
    }

    /// `$bytes/box (ref null any) -> (ref $rope/bytes)`: a small-canonical `Bytes` as a rope — an immediate is materialised into a fresh leaf, a rope passes through. The entry every rope-shaped consumer pays where a bare `ref.cast` would reject the immediate form.
    pub fn bytes_box_func(&self) -> curios_wasm::FuncName {
        self.bytes_box
            .get_or_init(|| curios_wasm::FuncName::from("bytes/box"))
            .clone()
    }

    pub fn bytes_box_used(&self) -> bool {
        self.bytes_box.get().is_some()
    }

    /// `$bytes/norm (ref $rope/bytes) -> (ref any)`: the canonical form of a byte rope — at most 3 bytes becomes the i31 (length in the top 2 payload bits, bytes LSB-first below), anything longer passes through. Every `Bytes` producer answers through this, which is what makes a mixed-representation pair unrepresentable.
    pub fn bytes_norm_func(&self) -> curios_wasm::FuncName {
        self.bytes_norm
            .get_or_init(|| curios_wasm::FuncName::from("bytes/norm"))
            .clone()
    }

    pub fn bytes_norm_used(&self) -> bool {
        self.bytes_norm.get().is_some()
    }

    /// `$bytes/push (ref $rope/bytes, i32) -> (ref $rope/bytes)`: a byte rope with one byte after it, in one piece where it is short.
    pub fn bytes_push_func(&self) -> curios_wasm::FuncName {
        self.bytes_push
            .get_or_init(|| curios_wasm::FuncName::from("bytes/push"))
            .clone()
    }

    pub fn bytes_push_used(&self) -> bool {
        self.bytes_push.get().is_some()
    }

    /// `$bytes/join (ref any, ref any) -> (ref any)`: two small-canonical `Bytes` that no immediate holds together, in one piece where the two are short. An empty side answers the other.
    pub fn bytes_join_func(&self) -> curios_wasm::FuncName {
        self.bytes_join
            .get_or_init(|| curios_wasm::FuncName::from("bytes/join"))
            .clone()
    }

    pub fn bytes_join_used(&self) -> bool {
        self.bytes_join.get().is_some()
    }

    /// `$list/embed (ref $elems) -> (ref $rope/list)`: the `List` mirror of [`bytes_embed_func`](Self::bytes_embed_func), for a list whose elements are the references they crossed as.
    pub fn list_embed_func(&self) -> curios_wasm::FuncName {
        self.list_embed
            .get_or_init(|| curios_wasm::FuncName::from("list/embed"))
            .clone()
    }

    pub fn list_embed_used(&self) -> bool {
        self.list_embed.get().is_some()
    }

    /// `$list/<leaf>/to_<payload>`, the helper a list of `leaf` crosses to a host through, marked for emission by this first use.
    pub fn scalars_force_func(&self, leaf: ScalarLeaf) -> curios_wasm::FuncName {
        record_leaf(&self.scalars_forces, leaf);
        curios_wasm::FuncName::from(format!(
            "list/{}/to_{}",
            leaf.name(),
            self.scalars_type(leaf)
        ))
    }

    /// The leaves whose `to_<payload>` helper the emitted code referenced.
    pub fn scalars_forces(&self) -> Vec<ScalarLeaf> {
        self.scalars_forces.borrow().clone()
    }

    /// `$list/<leaf>/of_<payload>`, the helper a host's list of `leaf` comes back through, marked for emission by this first use.
    pub fn scalars_embed_func(&self, leaf: ScalarLeaf) -> curios_wasm::FuncName {
        record_leaf(&self.scalars_embeds, leaf);
        curios_wasm::FuncName::from(format!(
            "list/{}/of_{}",
            leaf.name(),
            self.scalars_type(leaf)
        ))
    }

    /// The leaves whose `of_<payload>` helper the emitted code referenced.
    pub fn scalars_embeds(&self) -> Vec<ScalarLeaf> {
        self.scalars_embeds.borrow().clone()
    }

    /// The number an `Flt` on the stack holds, where it is known to be one: what crosses to a host, alone or as a list's element.
    pub fn flt_read_instrs(&self) -> Vec<curios_wasm::Instr> {
        vec![
            curios_wasm::Instr::RefCast {
                ref_type: curios_wasm::RefType {
                    is_nullable: false,
                    heap_type: curios_wasm::HeapType::Concrete(self.flt_type()),
                },
            },
            curios_wasm::Instr::StructGet {
                type_name: self.flt_type(),
                field_name: self.special_field(),
            },
        ]
    }

    /// Box one raw scalar the host answered, alone or as a list's element: a `Nat`'s `i64` read unsigned through `big/of_u64` and an `Int`'s read signed through `big/of_i64`, each answering the i31 below `2³⁰` in magnitude and the boxed magnitude past it; a `Bool` is its own i31. An `Flt` alone stays the raw `f64` the block it resumes into holds at its carrier (`resume_target`, `machine/structurize.rs`), so it has no box here; one a list holds is boxed by `box_instrs`.
    pub fn box_word_instrs(&self, scalar: WireScalar) -> Vec<curios_wasm::Instr> {
        match scalar {
            WireScalar::Nat => vec![call(&self.big_func(BigHelper::OfU64))],
            WireScalar::Int => vec![call(&self.big_func(BigHelper::OfI64))],
            WireScalar::Bool | WireScalar::Byte => vec![curios_wasm::Instr::RefI31],
            WireScalar::Flt => vec![],
        }
    }

    /// `$list/bytes/embed (ref $elems) -> (ref $rope/list)`: embed a `List(Bytes)` host result *deeply* — each raw `$bytes` element into a leaf (in place; the host-built array is fresh), then the outer array.
    pub fn list_bytes_embed_func(&self) -> curios_wasm::FuncName {
        self.list_bytes_embed
            .get_or_init(|| curios_wasm::FuncName::from("list/bytes/embed"))
            .clone()
    }

    pub fn list_bytes_embed_used(&self) -> bool {
        self.list_bytes_embed.get().is_some()
    }

    /// `$bytes/slice (ref $rope/bytes, i32, i32) -> (ref $rope/bytes)`, taking a start and a *count*: the `Bytes` view constructor, O(1) over a flat-available base — bounds-check, answer the empty leaf or the whole rope on the trivial windows, collapse a view-of-view, and force an uncached node base, O(n) once and memoized, so every `view` it builds reads through in O(1).
    pub fn bytes_slice_func(&self) -> curios_wasm::FuncName {
        self.bytes_slice
            .get_or_init(|| curios_wasm::FuncName::from("bytes/slice"))
            .clone()
    }

    pub fn bytes_slice_used(&self) -> bool {
        self.bytes_slice.get().is_some()
    }

    /// `$list/slice (ref $rope/list, i32, i32) -> (ref $rope/list)`: the `List` mirror of [`bytes_slice_func`](Self::bytes_slice_func).
    pub fn list_slice_func(&self) -> curios_wasm::FuncName {
        self.list_slice
            .get_or_init(|| curios_wasm::FuncName::from("list/slice"))
            .clone()
    }

    pub fn list_slice_used(&self) -> bool {
        self.list_slice.get().is_some()
    }

    /// `$bytes/read (ref $rope/bytes, i32) -> i32`: one byte read — straight off a leaf payload, through a `view`'s window without forcing, off a node's cache, and at an uncached node from the child that holds the byte where that child is flat-available, with `$bytes/force` (memoized) only where it is not.
    pub fn bytes_read_func(&self) -> curios_wasm::FuncName {
        self.bytes_read
            .get_or_init(|| curios_wasm::FuncName::from("bytes/read"))
            .clone()
    }

    pub fn bytes_read_used(&self) -> bool {
        self.bytes_read.get().is_some()
    }

    /// `$list/read (ref $rope/list, i32) -> anyref`: the `List` mirror of [`bytes_read_func`](Self::bytes_read_func).
    pub fn list_read_func(&self) -> curios_wasm::FuncName {
        self.list_read
            .get_or_init(|| curios_wasm::FuncName::from("list/read"))
            .clone()
    }

    pub fn list_read_used(&self) -> bool {
        self.list_read.get().is_some()
    }

    /// `$bytes/resolve (ref $rope/bytes) -> (ref null $bytes, i32, i32)`: where a rope's run already lies flat, for a read that keeps the run it last resolved — `RopeEmitter::emit_resolve_func`'s.
    pub fn bytes_resolve_func(&self) -> curios_wasm::FuncName {
        self.bytes_resolve
            .get_or_init(|| curios_wasm::FuncName::from("bytes/resolve"))
            .clone()
    }

    pub fn bytes_resolve_used(&self) -> bool {
        self.bytes_resolve.get().is_some()
    }

    /// `$list/resolve (ref $rope/list) -> (ref null $elems, i32, i32)`: the `List` mirror of [`bytes_resolve_func`](Self::bytes_resolve_func).
    pub fn list_resolve_func(&self) -> curios_wasm::FuncName {
        self.list_resolve
            .get_or_init(|| curios_wasm::FuncName::from("list/resolve"))
            .clone()
    }

    pub fn list_resolve_used(&self) -> bool {
        self.list_resolve.get().is_some()
    }

    /// `$bytes/eql (ref $rope/bytes, ref $rope/bytes) -> i32`: whole-value byte equality — unequal rope lengths answer without forcing, equal lengths force both payloads once and compare bytewise.
    pub fn bytes_eql_func(&self) -> curios_wasm::FuncName {
        self.bytes_eql
            .get_or_init(|| curios_wasm::FuncName::from("bytes/eql"))
            .clone()
    }

    pub fn bytes_eql_used(&self) -> bool {
        self.bytes_eql.get().is_some()
    }

    /// `$bytes/replicate (i32 count, i32 atom) -> (ref $rope/bytes)`: `count` copies of one byte, as one flat leaf.
    pub fn bytes_replicate_func(&self) -> curios_wasm::FuncName {
        self.bytes_replicate
            .get_or_init(|| curios_wasm::FuncName::from("bytes/replicate"))
            .clone()
    }

    pub fn bytes_replicate_used(&self) -> bool {
        self.bytes_replicate.get().is_some()
    }

    /// `$list/map (ref $rope/list, ref $envr/1) -> (ref $rope/list)`: apply a unary closure to every element of the forced payload, filling a fresh leaf.
    pub fn list_map_func(&self) -> curios_wasm::FuncName {
        self.list_map
            .get_or_init(|| curios_wasm::FuncName::from("list/map"))
            .clone()
    }

    pub fn list_map_used(&self) -> bool {
        self.list_map.get().is_some()
    }

    pub fn tuple_types(&self) -> impl Iterator<Item = (usize, curios_wasm::TypeName)> {
        self.tuple_types
            .iter()
            .map(|(arity, type_name)| (*arity, type_name.clone()))
    }

    /// The widths a read of field `index` of `value_name` tests for, ascending: of those the module builds that hold the field, the ones that may reach the read, or every one where nothing says which may.
    pub fn tuple_widths(&self, value_name: &EmissionValueName, index: usize) -> Vec<usize> {
        let reaching = self.tuples.get(value_name);
        self.tuple_types
            .keys()
            .copied()
            .filter(|width| *width > index)
            .filter(|width| reaching.is_none_or(|widths| widths.contains(width)))
            .collect()
    }

    /// Whether the difference `value_name` holds never stops at zero, so that it is written with no clamp.
    pub fn is_exact(&self, value_name: &EmissionValueName) -> bool {
        self.exact.contains(value_name)
    }

    /// Every declared row type, with the carrier of each slot its struct holds.
    pub fn row_types(
        &self,
    ) -> impl Iterator<
        Item = (
            curios_cps::RowId,
            curios_wasm::TypeName,
            &[curios_cps::Slot],
        ),
    > {
        self.row_types
            .iter()
            .map(|(row, (type_name, slots))| (*row, type_name.clone(), slots.as_slice()))
    }

    /// How a value is loaded to fill `slot`, and how a read of it is coerced back.
    ///
    /// A typed reference slot admits null, because the slots a narrow constructor leaves unwritten hold one; every other carrier is loaded exactly as any position naming it.
    pub fn slot_load_as(&self, slot: curios_cps::Slot) -> LoadAs {
        match slot {
            curios_cps::Slot::Tag | curios_cps::Slot::Nat => LoadAs::Nat,
            curios_cps::Slot::Flt => LoadAs::Flt,
            curios_cps::Slot::List => LoadAs::ConcreteOrNull(self.list_rope().base.clone()),
            curios_cps::Slot::Closure(arity) => LoadAs::ConcreteOrNull(self.find_envr_type(arity)),
            curios_cps::Slot::Row(row) => LoadAs::ConcreteOrNull(self.find_row_type(row)),
            curios_cps::Slot::Opaque => LoadAs::Null,
        }
    }

    /// Whether some rebuild writes `row`'s slot `index`, which its struct then declares mutable: every other slot stays immutable, so an engine reads it as the constant its construction stored.
    pub fn slot_written(&self, row: curios_cps::RowId, index: usize) -> bool {
        self.rebuilt
            .get(&row)
            .is_some_and(|slots| slots.contains(&index))
            && self.row_slots(row).len() < curios_wasm::Envelope::ENGINES.fields
    }

    /// The carriers of `row`'s slots.
    pub fn row_slots(&self, row: curios_cps::RowId) -> &[curios_cps::Slot] {
        &self
            .row_types
            .get(&row)
            .unwrap_or_else(|| panic!("`Table` lacks a type for row `{}`", row))
            .1
    }

    pub fn find_row_type(&self, row: curios_cps::RowId) -> curios_wasm::TypeName {
        self.row_types
            .get(&row)
            .unwrap_or_else(|| panic!("`Table` lacks a type for row `{}`", row))
            .0
            .clone()
    }

    pub fn find_tuple_type(&self, arity: usize) -> curios_wasm::TypeName {
        self.tuple_types
            .get(&arity)
            .unwrap_or_else(|| panic!("`Table` lacks tuple type for arity `{}`", arity))
            .clone()
    }

    pub fn tuple_field(index: usize) -> curios_wasm::FieldName {
        curios_wasm::FieldName::from(index.to_string())
    }

    pub fn envr_types(&self) -> impl Iterator<Item = curios_wasm::TypeName> {
        self.envr_types.values().cloned()
    }

    pub fn find_envr_type(&self, arity: usize) -> curios_wasm::TypeName {
        self.envr_types
            .get(&arity)
            .unwrap_or_else(|| panic!("`Table` lacks environment type for arity `{}`", arity))
            .clone()
    }

    pub fn clsr_types(&self) -> impl Iterator<Item = (usize, curios_wasm::TypeName)> {
        self.clsr_types
            .iter()
            .map(|(arity, type_name)| (*arity, type_name.clone()))
    }

    pub fn find_clsr_type(&self, arity: usize) -> curios_wasm::TypeName {
        self.clsr_types
            .get(&arity)
            .unwrap_or_else(|| panic!("`Table` lacks closure type for arity `{}`", arity))
            .clone()
    }

    pub fn func_types(&self) -> impl Iterator<Item = (&Signature, curios_wasm::TypeName)> {
        self.func_types
            .iter()
            .map(|(signature, type_name)| (signature, type_name.clone()))
    }

    pub fn find_func_type(&self, signature: &Signature) -> curios_wasm::TypeName {
        self.func_types
            .get(signature)
            .unwrap_or_else(|| panic!("`Table` lacks function type for `{signature:?}`"))
            .clone()
    }

    /// The carrier a scalar const is held at in a register and the instruction that is its value there, or `None` for a const no register holds.
    pub fn const_register(
        &self,
        const_name: &EmissionValueName,
    ) -> Option<(curios_cps::Repr, curios_wasm::Instr)> {
        self.const_registers.get(const_name).cloned()
    }

    pub fn find_const(&self, const_name: &EmissionValueName) -> curios_wasm::GlobalName {
        self.consts
            .get(const_name)
            .unwrap_or_else(|| panic!("`Table` lacks const `{}`", const_name))
            .clone()
    }

    /// The carrier this value is held at in a register, or `None` when it is held behind a reference.
    pub fn raw_carrier(&self, value_name: &EmissionValueName) -> Option<curios_cps::Repr> {
        self.raw.get(value_name).copied()
    }

    /// The wasm type this value's local is declared at: the machine type of its carrier when it is held in a register, the environment type of the closures it is known to hold, and the top reference type otherwise.
    ///
    /// A carrier that is itself a reference is never answered — a register holds a scalar alone — and it stands beside `None` rather than panicking because a representation that cannot be held raw and a value that was never offered one are the same fact, and this function's job is to state it once.
    pub fn local_type(&self, value_name: &EmissionValueName) -> curios_wasm::ValType {
        match self.raw_carrier(value_name) {
            Some(curios_cps::Repr::Nat | curios_cps::Repr::Length) => {
                curios_wasm::ValType::Num(curios_wasm::NumType::I32)
            }
            Some(curios_cps::Repr::Flt) => curios_wasm::ValType::Num(curios_wasm::NumType::F64),
            Some(
                curios_cps::Repr::Number
                | curios_cps::Repr::Bytes
                | curios_cps::Repr::List
                | curios_cps::Repr::Ref,
            )
            | None => self
                .static_type(value_name)
                .map_or(Table::top_type(true), |(type_name, _)| {
                    concrete_val(type_name, true)
                }),
        }
    }

    /// The `Nat` literal `value_name` is bound to, where it is bound to one.
    pub fn nat_literal(&self, value_name: &EmissionValueName) -> Option<&'a Natural> {
        match self.literals.get(value_name)? {
            EmissionData::Nat(literal) => Some(literal),
            _ => None,
        }
    }

    /// The `Int` literal `value_name` is bound to, where it is bound to one.
    pub fn int_literal(&self, value_name: &EmissionValueName) -> Option<&'a Integer> {
        match self.literals.get(value_name)? {
            EmissionData::Int(literal) => Some(literal),
            _ => None,
        }
    }

    /// The heap type `value_name` is declared at where it is narrower than the uniform reference, with the arity of the closures it holds: a closure construction's own environment, and the arity's environment base for a value the representation analysis knows holds closures of it.
    pub fn static_type(
        &self,
        value_name: &EmissionValueName,
    ) -> Option<(curios_wasm::TypeName, usize)> {
        if let Some(closure) = self.constructed.get(value_name) {
            let data = self.find_clsr(closure);
            return Some((data.envr_type(), data.arity()));
        }
        self.closures
            .get(value_name)
            .map(|&arity| (self.find_envr_type(arity), arity))
    }

    /// Whether a value declared at `value_name`'s own type is already a `target`, so entering it as one casts nothing: its own environment type, or its arity's base.
    pub fn is_static(
        &self,
        value_name: &EmissionValueName,
        target: &curios_wasm::TypeName,
    ) -> bool {
        self.static_type(value_name)
            .is_some_and(|(type_name, arity)| {
                type_name == *target || self.find_envr_type(arity) == *target
            })
    }

    pub fn find_clsr(&self, clsr_name: &EmissionClosureName) -> &ClsrData<'a> {
        self.clsrs
            .get(clsr_name)
            .unwrap_or_else(|| panic!("`Table` lacks closure `{}`", clsr_name))
    }

    pub fn find_func(&self, func_name: &EmissionFunctionName) -> &FuncData<'a> {
        self.funcs
            .get(func_name)
            .unwrap_or_else(|| panic!("`Table` lacks func `{}`", func_name))
    }
}

#[cfg(test)]
mod tests;

/// Record `leaf` once, in first-use order.
fn record_leaf(used: &RefCell<Vec<ScalarLeaf>>, leaf: ScalarLeaf) {
    let mut used = used.borrow_mut();
    if !used.contains(&leaf) {
        used.push(leaf);
    }
}
