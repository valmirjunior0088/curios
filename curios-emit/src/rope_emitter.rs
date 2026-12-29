//! The shared rope helper functions. Straight-line sequences are inlined at their use site; anything the emitter writes as a *loop* is a helper here instead, so its mutable scratch locals are zeroed by the fresh activation rather than leaking across executions of one call site. Among them:
//!
//! - `$<carrier>/force` flattens a `Bytes` or `List` rope to its payload array: the leaf answers its payload, a cached node its cache, a list's version its payload, sealed, and everything else is written by `$<carrier>/write`, which puts each piece at the offset the lengths before it give and recurses into the shorter of two halves still to be walked, so its depth is at most 31 calls whatever the rope's and it allocates nothing but the payload. The run's first piece decides where it goes, before anything is written: a flattened node whose run ends at its payload's written extent hands over that payload's room, and the write fills the other pieces past the extent; any other first piece leaves a fresh payload, with room twice the run where the entry is a node and the piece a flattened node, and exactly the run otherwise. Only an entry *node* memoizes — intermediates are usually garbage the moment the walk passes them, and a view's fill is a single window copy of exactly its own size.
//! - `$<carrier>/exact` answers a run as a payload exactly its length — the forced payload where its array is the run's, a copy of the run otherwise — for what leaves the rope as a flat array: a leaf made over a forced payload, and a host operand.
//! - `$list/set` answers a list with one element written, the one it was handed reading as it did: it copies the run once and answers a version, whose payload the next update writes in place ([README](../README.md#a-list-that-is-written-has-a-version)).
//! - `$list/version/payload` answers a version's payload, one of its own where it had handed its own on.
//! - `$list/overwrite` writes one element into the payload of a leaf the rebuild in place proved nothing else holds, and hands anything else to `$list/set`, told that nothing else holds it.
//! - `$<carrier>/embed` places a host-built flat payload into a fresh leaf on re-entry.
//! - `$<carrier>/slice` builds the window, O(1) over a flat-available base: bounds-check, the trivial windows answer an empty leaf or the rope itself, a view collapses (so windows never stack), and an uncached node base is forced first — O(n) once, which memoizes — so every `view` in existence has a *flat-available* base (a leaf or a cached node).
//! - `$<carrier>/read` answers one element: off a leaf payload, off a list's version or through the newer ones, *through* a view's window without forcing (the invariant above makes that O(1)), off a flattened node's cache, and at a node never flattened from the child that holds the element where that child is flat-available — so a read of what was just appended copies nothing — with `force` only where the child is not.
//! - `$bytes/push` and `$bytes/join` answer a byte rope with a byte after it and two packed values one after the other: one leaf of the bytes copied where the run is short ([`SHORT_RUN`]), and a node otherwise ([README](../README.md#a-short-run-of-bytes-is-one-piece)).
//! - `$bytes/eql` compares two `Bytes` ropes bytewise: unequal lengths answer without forcing, equal lengths force both payloads once and walk them.
//! - `$list/map` applies a unary closure to every element of the forced payload, filling a fresh leaf.
//!
//! The `list/bytes` variants are the host boundary's deep forms: a `List(Bytes)` wire value carries `Bytes`-shaped *elements*, which the host lifts and lowers as raw `$bytes` — so params force each element too, and results embed each element back. A list of scalars crosses flat, one element per value — `$longs` for a `Nat` or `Int`, `$words` for a `Bool`: `$list/<leaf>/to_<payload>` narrows each element on the way out and `$list/<leaf>/of_<payload>` boxes each on the way back, so a host never builds or reads a guest box.

mod force_walk;
use force_walk::*;

use super::{
    BigHelper, Chunk, ImmediateLayout, RopeData, ScalarLeaf, Scope, Shape, Table, VersionData,
    block, box_instrs, br, br_if, branch, call, cast, concrete_val, declare_helper, either,
    field_get, field_set, get, i32_const, i32_type, i64_const, i64_type, null, null_instrs, repeat,
    set, tee, when,
};

use std::iter;

/// The longest run of bytes an append or a concatenation answers in one piece.
///
/// It is the longest whose copy allocates no more than adding one byte by a node does. Under the copying collector an object is its fields behind a header of sixteen octets, rounded up to sixteen: a leaf takes 32, a node 48 and the array of `n` bytes, whose length stands before them, `20 + n` rounded. A byte appended by a node makes the node, a leaf and an array of one, 112 octets, and a copy a leaf and an array of the whole run, 112 at sixty bytes.
pub const SHORT_RUN: i32 = 60;

#[derive(Debug)]
pub struct RopeEmitter<'a, 'b> {
    table: &'a Table<'a>,
    module: &'b mut curios_wasm::Module,
}

impl<'a, 'b> RopeEmitter<'a, 'b> {
    pub fn new(table: &'a Table<'a>, module: &'b mut curios_wasm::Module) -> Self {
        Self { table, module }
    }

    /// Declare one helper with these parameters and locals, answering `result`.
    fn add_helper(
        &mut self,
        func_name: curios_wasm::FuncName,
        params: Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
        result: curios_wasm::ValType,
        locals: Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
        instrs: Vec<curios_wasm::Instr>,
    ) {
        declare_helper(
            self.module,
            func_name,
            Scope { params, locals },
            [result],
            instrs,
        );
    }

    /// `$<carrier>/force (ref <base>) -> (ref <payload>)`, with the `$<carrier>/write` it calls.
    ///
    /// ```wat
    /// if r.tag == 0                  → r.payload      ;; leaf
    /// if r.tag == 1 && r.cache != null → r.cache      ;; already forced
    /// if r.tag == 3 → r.sealed := 1; its payload      ;; a list's version
    /// first := r; while first is a node never flattened: first := first.left
    /// out := first's payload, its room claimed, or a fresh one     ;; before anything is written
    /// write(r, out, 0, claimed)
    /// if r.tag == 1:                                  ;; memoize, release tree
    ///   r.cache := out; r.room := room; r.left := null; r.right := null
    /// ```
    ///
    /// The first piece decides where the run goes ([`ForceWalk::place_first`]): a flattened node whose run ends at its payload's written extent hands the run its payload, the write then filling only the pieces after it, and every other first piece leaves the run a fresh payload. The write puts every piece at the offset the lengths before it give ([`ForceWalk::write_body`]). An entry *view* is not memoized (its fields are immutable): its fill is one window copy of exactly its own size, so there is nothing quadratic to fence off.
    pub fn emit_force_func(
        &mut self,
        rope: &RopeData,
        func_name: curios_wasm::FuncName,
        write: curios_wasm::FuncName,
    ) {
        let walk = ForceWalk::new(rope);

        let mut instrs = walk.entry_shortcuts();
        instrs.extend(walk.find_first());
        instrs.extend(walk.place_first());
        instrs.extend(walk.write_entry(&write));
        instrs.extend(walk.memoize_entry_node());

        self.add_helper(
            func_name,
            walk.force_params(),
            concrete_val(rope.payload.clone(), false),
            walk.force_locals(),
            instrs,
        );
        let body = walk.write_body(&write);
        declare_helper(
            self.module,
            write,
            Scope {
                params: walk.write_params(),
                locals: walk.write_locals(),
            },
            [],
            body,
        );
    }

    /// `$<carrier>/exact (ref <base>) -> (ref <payload>)`: a run as a payload exactly its length.
    ///
    /// ```wat
    /// p := force(r)
    /// if p.len == r.len → p                  ;; the payload is the run
    /// out := array.new_default <payload> r.len
    /// array.copy out[0..] <- p[0..r.len]
    /// ```
    ///
    /// A flattened node's payload may hold room past its run, which a reader of the rope never sees, since every read is bounded by a `len`. What leaves the rope as a flat array is read by its array's length instead — a leaf, whose inline read leaves its bounds to the engine's trap on the array, and a host, which lifts the whole array — so it takes the run exactly.
    pub fn emit_exact_func(
        &mut self,
        rope: &RopeData,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let r = curios_wasm::LocalName::from("r");
        let p = curios_wasm::LocalName::from("p");
        let n = curios_wasm::LocalName::from("n");
        let out = curios_wasm::LocalName::from("out");

        let instrs = wasm![
            get(&r),
            call(&force_func),
            set(&p),
            get(&r),
            field_get(&rope.base, &rope.len_field),
            set(&n),
            get(&p),
            curios_wasm::Instr::ArrayLen,
            get(&n),
            curios_wasm::Instr::I32Eq,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("exact"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    get(&p),
                    curios_wasm::Instr::RefAsNonNull,
                    curios_wasm::Instr::Return,
                ],
                else_instructions: vec![],
            },
            get(&n),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: rope.payload.clone(),
            },
            set(&out),
            get(&out),
            i32_const(0),
            get(&p),
            i32_const(0),
            get(&n),
            curios_wasm::Instr::ArrayCopy {
                target_name: rope.payload.clone(),
                source_name: rope.payload.clone(),
            },
            get(&out),
            curios_wasm::Instr::RefAsNonNull,
        ];

        self.add_helper(
            func_name,
            vec![(r, concrete_val(rope.base.clone(), false))],
            concrete_val(rope.payload.clone(), false),
            vec![
                (p, concrete_val(rope.payload.clone(), true)),
                (n, i32_type()),
                (out, concrete_val(rope.payload.clone(), true)),
            ],
            instrs,
        );
    }

    /// `$list/set (ref $rope/list, i32, ref null any, i32) -> (ref $rope/list)`: the list with one element written, the one handed in reading as it did. `alone` is 1 where the rebuild in place proved nothing else holds that one, which is then written itself where its shape admits it.
    ///
    /// ```wat
    /// if r is a version, not sealed:
    ///   out := $list/version/payload(r)
    ///   if alone: out[i] := x; return r
    ///   if r.behind < r.len:
    ///     w := version{r.len, out, behind: r.behind + 1}
    ///     r := version{r.len, no payload, i, out[i], w}
    ///     out[i] := x; return w
    /// ;; sealed, or as many versions behind it as it is long: it keeps its payload
    /// out := a copy of force(r); out[i] := x  ;; a version it forces, it seals
    /// if alone or r.len < SHORTEST: return leaf{r.len, out}
    /// version{r.len, out, behind: 0}
    /// ```
    ///
    /// Told `alone`, it writes into a version that has others behind it: a list set from one that lives on is stated shared, so none of those is read again.
    pub fn emit_set_func(
        &mut self,
        rope: &RopeData,
        version: &VersionData,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let [r, i, x, alone, n, out, v, w] =
            ["r", "i", "x", "alone", "n", "out", "v", "w"].map(curios_wasm::LocalName::from);
        let version_type = &version.type_name;

        let written = || {
            wasm![
                get(&out),
                get(&i),
                get(&x),
                curios_wasm::Instr::ArraySet {
                    type_name: rope.payload.clone(),
                },
            ]
        };
        // A new version over `out`, which nothing sealed or read yet.
        let version_over_out = |behind: Vec<curios_wasm::Instr>| {
            let (sealed, index, reads) = (i32_const(0), i32_const(0), i32_const(0));
            let (element, newer) = (null_instrs(), null_instrs());
            wasm![
                Shape::Version.tag(),
                get(&n),
                get(&out),
                sealed,
                behind,
                index,
                element,
                newer,
                reads,
                curios_wasm::Instr::StructNew {
                    type_name: version_type.clone(),
                },
            ]
        };

        let proved = wasm![written(), get(&r), curios_wasm::Instr::Return];
        // The element is read first, so an index past the run's end traps with the list as it was.
        let handed_on = wasm![
            version.write(
                &v,
                &version.element_field,
                vec![
                    get(&out),
                    get(&i),
                    curios_wasm::Instr::ArrayGet {
                        type_name: rope.payload.clone(),
                    },
                ],
            ),
            version_over_out(wasm![
                version.read(&v, &version.behind_field),
                i32_const(1),
                curios_wasm::Instr::I32Add,
            ]),
            set(&w),
            version.write(&v, &version.index_field, vec![get(&i)]),
            version.write(&v, &version.newer_field, vec![get(&w)]),
            version.write(&v, &version.reads_field, vec![i32_const(0)]),
            version.write(&v, &rope.payload_field, vec![null(&rope.payload)]),
            written(),
            get(&w),
            curios_wasm::Instr::RefAsNonNull,
            curios_wasm::Instr::Return,
        ];
        let unsealed = wasm![
            get(&v),
            curios_wasm::Instr::RefAsNonNull,
            call(&version.payload_func),
            set(&out),
            get(&alone),
            when(proved),
            version.read(&v, &version.behind_field),
            get(&n),
            curios_wasm::Instr::I32LtU,
            when(handed_on),
        ];
        let instrs = wasm![
            get(&r),
            field_get(&rope.base, &rope.len_field),
            set(&n),
            rope.is(&r, Shape::Version),
            when(wasm![
                get(&r),
                cast(version_type),
                set(&v),
                version.read(&v, &version.sealed_field),
                curios_wasm::Instr::I32Eqz,
                when(unsealed),
            ]),
            get(&n),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: rope.payload.clone(),
            },
            set(&out),
            get(&out),
            i32_const(0),
            get(&r),
            call(&force_func),
            i32_const(0),
            get(&n),
            curios_wasm::Instr::ArrayCopy {
                target_name: rope.payload.clone(),
                source_name: rope.payload.clone(),
            },
            written(),
            get(&alone),
            get(&n),
            i32_const(VersionData::SHORTEST),
            curios_wasm::Instr::I32LtU,
            curios_wasm::Instr::I32Or,
            when(vec![
                Shape::Leaf.tag(),
                get(&n),
                get(&out),
                curios_wasm::Instr::RefAsNonNull,
                curios_wasm::Instr::StructNew {
                    type_name: rope.leaf.clone(),
                },
                curios_wasm::Instr::Return,
            ]),
            version_over_out(vec![i32_const(0)]),
        ];

        self.add_helper(
            func_name,
            vec![
                (r, concrete_val(rope.base.clone(), false)),
                (i, i32_type()),
                (x, Table::top_type(true)),
                (alone, i32_type()),
            ],
            concrete_val(rope.base.clone(), false),
            vec![
                (n, i32_type()),
                (out, concrete_val(rope.payload.clone(), true)),
                (v, concrete_val(version_type.clone(), true)),
                (w, concrete_val(version_type.clone(), true)),
            ],
            instrs,
        );
    }

    /// `$list/version/payload (ref $rope/list/version) -> (ref $elems)`: the version's payload, one of its own where it had handed its own on.
    ///
    /// ```wat
    /// if v.payload != null → v.payload
    /// cur := v; prev := null
    /// while cur.payload == null: next := cur.newer; cur.newer := prev; prev := cur; cur := next
    /// out := a copy of cur.payload
    /// while prev != null: out[prev.index] := prev.element; next := prev.newer; prev.newer := cur; prev, cur := next, prev
    /// v := version{v.len, out, v.behind}
    /// ```
    ///
    /// **The way is turned round as it is followed and put back as it is returned along.** What each version on it holds stood there before what the newer ones hold, so they are written from the one beside the payload down to `v`, whose own is written last; and the way pointing back meanwhile is what that takes in place of a stack.
    ///
    /// **`behind` stays.** The versions behind `v` are read through it still, so however often one between them takes a payload of its own, none stands further from a payload than the list is long.
    pub fn emit_version_payload_func(&mut self, rope: &RopeData, version: &VersionData) {
        let [v, cur, prev, next, out] =
            ["v", "cur", "prev", "next", "out"].map(curios_wasm::LocalName::from);
        let version_type = &version.type_name;

        let turned = repeat(
            "newer",
            wasm![
                version.read(&cur, &rope.payload_field),
                curios_wasm::Instr::RefIsNull,
                when(wasm![
                    version.read(&cur, &version.newer_field),
                    set(&next),
                    version.write(&cur, &version.newer_field, vec![get(&prev)]),
                    get(&cur),
                    set(&prev),
                    get(&next),
                    set(&cur),
                    br("newer"),
                ]),
            ],
        );
        let put_back = repeat(
            "back",
            wasm![
                get(&prev),
                curios_wasm::Instr::RefIsNull,
                curios_wasm::Instr::I32Eqz,
                when(wasm![
                    get(&out),
                    version.read(&prev, &version.index_field),
                    version.read(&prev, &version.element_field),
                    curios_wasm::Instr::ArraySet {
                        type_name: rope.payload.clone(),
                    },
                    version.read(&prev, &version.newer_field),
                    set(&next),
                    version.write(&prev, &version.newer_field, vec![get(&cur)]),
                    get(&prev),
                    set(&cur),
                    get(&next),
                    set(&prev),
                    br("back"),
                ]),
            ],
        );
        let instrs = wasm![
            version.read(&v, &rope.payload_field),
            tee(&out),
            curios_wasm::Instr::RefIsNull,
            curios_wasm::Instr::I32Eqz,
            when(vec![
                get(&out),
                curios_wasm::Instr::RefAsNonNull,
                curios_wasm::Instr::Return,
            ]),
            get(&v),
            set(&cur),
            turned,
            version.read(&v, &rope.len_field),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: rope.payload.clone(),
            },
            set(&out),
            get(&out),
            i32_const(0),
            version.read(&cur, &rope.payload_field),
            i32_const(0),
            version.read(&v, &rope.len_field),
            curios_wasm::Instr::ArrayCopy {
                target_name: rope.payload.clone(),
                source_name: rope.payload.clone(),
            },
            put_back,
            version.write(&v, &rope.payload_field, vec![get(&out)]),
            version.write(&v, &version.element_field, null_instrs()),
            version.write(&v, &version.newer_field, null_instrs()),
            get(&out),
            curios_wasm::Instr::RefAsNonNull,
        ];

        self.add_helper(
            version.payload_func.clone(),
            vec![(v, concrete_val(version_type.clone(), false))],
            concrete_val(rope.payload.clone(), false),
            vec![
                (cur, concrete_val(version_type.clone(), true)),
                (prev, concrete_val(version_type.clone(), true)),
                (next, concrete_val(version_type.clone(), true)),
                (out, concrete_val(rope.payload.clone(), true)),
            ],
            instrs,
        );
    }

    /// `$list/overwrite (ref $rope/list, i32, ref null any) -> (ref $rope/list)`: the list with one element written, where the rebuild in place proved nothing else holds it: into a leaf's own payload, and any other shape is `$list/set`'s, told so.
    ///
    /// ```wat
    /// if r is a leaf → r.payload[i] := x; r                ;; traps past the run's end
    /// $list/set(r, i, x, alone: 1)
    /// ```
    ///
    /// It holds the one write and the call alone, since a loop the proof reaches pays for what stands here at every step.
    pub fn emit_overwrite_func(
        &mut self,
        rope: &RopeData,
        func_name: curios_wasm::FuncName,
        set_func: curios_wasm::FuncName,
    ) {
        let r = curios_wasm::LocalName::from("r");
        let i = curios_wasm::LocalName::from("i");
        let x = curios_wasm::LocalName::from("x");

        let instrs = wasm![
            get(&r),
            curios_wasm::Instr::RefTest {
                ref_type: curios_wasm::RefType {
                    is_nullable: false,
                    heap_type: curios_wasm::HeapType::Concrete(rope.leaf.clone()),
                },
            },
            when(vec![
                get(&r),
                cast(&rope.leaf),
                field_get(&rope.leaf, &rope.payload_field),
                get(&i),
                get(&x),
                curios_wasm::Instr::ArraySet {
                    type_name: rope.payload.clone(),
                },
                get(&r),
                curios_wasm::Instr::Return,
            ]),
            get(&r),
            get(&i),
            get(&x),
            i32_const(1),
            call(&set_func),
        ];

        self.add_helper(
            func_name,
            vec![
                (r, concrete_val(rope.base.clone(), false)),
                (i, i32_type()),
                (x, Table::top_type(true)),
            ],
            concrete_val(rope.base.clone(), false),
            vec![],
            instrs,
        );
    }

    /// `$<carrier>/slice (ref <base>, i32, i32) -> (ref <base>)`, taking a start and a *count*.
    ///
    /// ```wat
    /// if s > r.len || n > r.len - s → unreachable      ;; the eager bounds trap
    /// if n == 0               → fresh empty leaf
    /// if s == 0 && n == r.len → r                      ;; whole-window alias
    /// if r.tag == 2           → view{2, n, r.base, r.offset + s}   ;; collapse
    /// if r.tag == 3           → r := leaf{r.len, force(r)}        ;; a list's version, sealed
    /// if r.tag == 1 && r.cache == null → call force(r) (drop)     ;; memoizes
    /// view{2, n, r, s}
    /// ```
    ///
    /// The count arrives as an operand, so nothing here computes one — and a reversed window cannot be spelled.
    ///
    /// The node arm's force is what maintains the read-through invariant: every `view` base is flat-available from birth, and stays so (a cache is written once, never cleared).
    pub fn emit_slice_func(
        &mut self,
        rope: &RopeData,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let r = curios_wasm::LocalName::from("r");
        let s = curios_wasm::LocalName::from("s");
        let n = curios_wasm::LocalName::from("n");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let locals = Vec::new();

        let mut instrs = Vec::new();

        // Bounds: the eager trap (an out-of-range window must not become a deferred — or never-taken — trap). A window is `(start, count)`, so a reversed range cannot be spelled, and only running past the end is left.
        //
        // Spelled `s > len || n > len - s` rather than `s + n > len` because the sum is i32 arithmetic and would wrap. The subtraction underflows when `s > len`, but the first test has already decided that case and both are evaluated before the `or`.
        instrs.extend([
            get(&s),
            get(&r),
            field_get(&rope.base, &rope.len_field),
            curios_wasm::Instr::I32GtU,
            get(&n),
            get(&r),
            field_get(&rope.base, &rope.len_field),
            get(&s),
            curios_wasm::Instr::I32Sub,
            curios_wasm::Instr::I32GtU,
            curios_wasm::Instr::I32Or,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("bounds"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: self.table.refuse_instrs(curios_cps::Panic::OutOfBounds),
                else_instructions: vec![],
            },
        ]);

        // The empty window is a fresh empty leaf. The count arrives as an operand, so nothing computes it.
        instrs.extend([
            get(&n),
            curios_wasm::Instr::I32Eqz,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("empty"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    Shape::Leaf.tag(),
                    curios_wasm::Instr::I32Const { value: 0 },
                    curios_wasm::Instr::I32Const { value: 0 },
                    curios_wasm::Instr::ArrayNewDefault {
                        type_name: rope.payload.clone(),
                    },
                    curios_wasm::Instr::StructNew {
                        type_name: rope.leaf.clone(),
                    },
                    curios_wasm::Instr::Return,
                ],
                else_instructions: vec![],
            },
        ]);

        // The whole window is the rope itself.
        instrs.extend([
            get(&s),
            curios_wasm::Instr::I32Eqz,
            get(&n),
            get(&r),
            field_get(&rope.base, &rope.len_field),
            curios_wasm::Instr::I32Eq,
            curios_wasm::Instr::I32And,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("whole"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![get(&r), curios_wasm::Instr::Return],
                else_instructions: vec![],
            },
        ]);

        // A view collapses onto its own base, so windows never stack.
        instrs.extend(wasm![
            rope.is(&r, Shape::View),
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("collapse"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    Shape::View.tag(),
                    get(&n),
                    get(&r),
                    cast(&rope.view),
                    field_get(&rope.view, &rope.base_field),
                    get(&r),
                    cast(&rope.view),
                    field_get(&rope.view, &rope.offset_field),
                    get(&s),
                    curios_wasm::Instr::I32Add,
                    curios_wasm::Instr::StructNew {
                        type_name: rope.view.clone(),
                    },
                    curios_wasm::Instr::Return,
                ],
                else_instructions: vec![],
            },
        ]);

        // A version's payload is cut as a leaf's. The leaf made for it is the window's base alone, which no program is handed: an overwrite of it would write what an older version is read through.
        if rope.version.is_some() {
            instrs.extend(wasm![
                rope.is(&r, Shape::Version),
                when(vec![
                    Shape::Leaf.tag(),
                    get(&r),
                    field_get(&rope.base, &rope.len_field),
                    get(&r),
                    call(&force_func),
                    curios_wasm::Instr::StructNew {
                        type_name: rope.leaf.clone(),
                    },
                    set(&r),
                ]),
            ]);
        }

        // An uncached node is forced first — memoized in place — so the view below reads through its cache.
        instrs.extend(wasm![
            rope.is(&r, Shape::Node),
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("node"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    get(&r),
                    cast(&rope.node),
                    field_get(&rope.node, &rope.cache_field),
                    curios_wasm::Instr::RefIsNull,
                    curios_wasm::Instr::If {
                        label_name: curios_wasm::LabelName::from("settle"),
                        block_type: curios_wasm::BlockType::Empty,
                        then_instructions: vec![
                            get(&r),
                            curios_wasm::Instr::Call {
                                func_name: force_func,
                            },
                            curios_wasm::Instr::Drop,
                        ],
                        else_instructions: vec![],
                    },
                ],
                else_instructions: vec![],
            },
        ]);

        instrs.extend([
            Shape::View.tag(),
            get(&n),
            get(&r),
            get(&s),
            curios_wasm::Instr::StructNew {
                type_name: rope.view.clone(),
            },
        ]);

        self.add_helper(
            func_name,
            vec![
                (r, concrete_val(rope.base.clone(), false)),
                (s, i32_val.clone()),
                (n, i32_val),
            ],
            concrete_val(rope.base.clone(), false),
            locals,
            instrs,
        );
    }

    /// What a read does at a node that was never flattened: it answers from the child that holds `i` where that child is flat-available — a leaf, a window, a flattened node — and flattens the node only where the child is not. On the way out `p` holds the payload to read and `j` the index within it.
    ///
    /// ```wat
    /// child := r.left
    /// if i >= child.len → j := i - child.len; child := r.right
    /// child.tag == 0 → p := child.payload
    /// child.tag == 2 → j := child.offset + j; p := the payload or cache of child.base
    /// child.tag == 3 → read(child, j)
    /// otherwise      → p := child.cache ?? (j := i; force(r))
    /// ```
    ///
    /// **One level, and no further.** A child that is itself unflattened would be read by a descent, and a walk over a deep chain that was never read would pay its depth at every read, where flattening the node makes each later read one array access. So an append then a read of the part just appended copies nothing, which is what a stream's reader and a push-then-peek loop do, and an alternation that reads the older part still flattens, at every second append — a flattening that copies only what was appended since, into the room its first piece's payload holds ([`Self::emit_force_func`]).
    fn unflattened_read_instrs(
        rope: &RopeData,
        force_func: &curios_wasm::FuncName,
        read_func: &curios_wasm::FuncName,
        [r, i, j, p, sb]: [&curios_wasm::LocalName; 5],
    ) -> Vec<curios_wasm::Instr> {
        let flat_base = curios_wasm::Instr::If {
            label_name: curios_wasm::LabelName::from("child_view_base"),
            block_type: curios_wasm::BlockType::Empty,
            then_instructions: vec![
                get(sb),
                cast(&rope.leaf),
                field_get(&rope.leaf, &rope.payload_field),
                set(p),
            ],
            else_instructions: vec![
                get(sb),
                cast(&rope.node),
                field_get(&rope.node, &rope.cache_field),
                set(p),
            ],
        };
        let through_view = vec![
            get(sb),
            cast(&rope.view),
            field_get(&rope.view, &rope.offset_field),
            get(j),
            curios_wasm::Instr::I32Add,
            set(j),
            get(sb),
            cast(&rope.view),
            field_get(&rope.view, &rope.base_field),
            set(sb),
            get(sb),
            field_get(&rope.base, &rope.tag_field),
            curios_wasm::Instr::I32Eqz,
            flat_base,
        ];
        let of_a_version = match &rope.version {
            Some(_) => wasm![
                rope.is(sb, Shape::Version),
                when(vec![
                    get(sb),
                    curios_wasm::Instr::RefAsNonNull,
                    get(j),
                    call(read_func),
                    curios_wasm::Instr::Return,
                ]),
            ],
            None => vec![],
        };
        let node_or_force = wasm![
            of_a_version,
            get(sb),
            cast(&rope.node),
            field_get(&rope.node, &rope.cache_field),
            set(p),
            get(p),
            curios_wasm::Instr::RefIsNull,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("child_node"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![get(r), call(force_func), set(p), get(i), set(j)],
                else_instructions: vec![],
            },
        ];

        vec![
            get(r),
            cast(&rope.node),
            field_get(&rope.node, &rope.left_field),
            set(sb),
            get(i),
            get(sb),
            field_get(&rope.base, &rope.len_field),
            curios_wasm::Instr::I32GeU,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("right"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    get(i),
                    get(sb),
                    field_get(&rope.base, &rope.len_field),
                    curios_wasm::Instr::I32Sub,
                    set(j),
                    get(r),
                    cast(&rope.node),
                    field_get(&rope.node, &rope.right_field),
                    set(sb),
                ],
                else_instructions: vec![],
            },
            get(sb),
            field_get(&rope.base, &rope.tag_field),
            curios_wasm::Instr::I32Eqz,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("child_leaf"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    get(sb),
                    cast(&rope.leaf),
                    field_get(&rope.leaf, &rope.payload_field),
                    set(p),
                ],
                else_instructions: wasm![
                    rope.is(sb, Shape::View),
                    curios_wasm::Instr::If {
                        label_name: curios_wasm::LabelName::from("child_view"),
                        block_type: curios_wasm::BlockType::Empty,
                        then_instructions: through_view,
                        else_instructions: node_or_force,
                    },
                ],
            },
        ]
    }

    /// `$<carrier>/read (ref <base>, i32) -> <element>`.
    ///
    /// ```wat
    /// if i >= r.len         → unreachable             ;; the eager bounds trap
    /// if r.tag == 0 → r.payload[i]                    ;; leaf
    /// if r.tag == 2 →                                 ;; view: read through
    ///   (r.base.tag == 0 ? r.base.payload : r.base.cache)[r.offset + i]
    /// if r.tag == 3 →                                 ;; a list's version: `read_version`
    /// r.cache != null → r.cache[i]                    ;; node: answer the memo
    /// otherwise → the child that holds i, or force(r) ;; `unflattened_read_instrs`
    /// ```
    ///
    /// The node arm probes the cache first: a cache is written once and never cleared, so on every walk over an already-forced rope the probe halves the serial call chain a per-element read costs — which is most of what a hot descent pays.
    ///
    /// Binary-sequence elements are packed bytes (`array.get_u`, an `i32` result); `List` elements are the top type (`array.get`).
    pub fn emit_read_func(
        &mut self,
        rope: &RopeData,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let packed = rope.payload == self.table.bytes_type();

        let r = curios_wasm::LocalName::from("r");
        let i = curios_wasm::LocalName::from("i");
        let p = curios_wasm::LocalName::from("p");
        let j = curios_wasm::LocalName::from("j");
        let sb = curios_wasm::LocalName::from("sb");
        let v = curios_wasm::LocalName::from("v");
        let e = curios_wasm::LocalName::from("e");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let mut locals = vec![
            (p.clone(), concrete_val(rope.payload.clone(), true)),
            (j.clone(), i32_val.clone()),
            (sb.clone(), concrete_val(rope.base.clone(), true)),
        ];
        if let Some(version) = &rope.version {
            let version_type = concrete_val(version.type_name.clone(), true);
            locals.extend([(v.clone(), version_type.clone()), (e.clone(), version_type)]);
        }

        let get_elem = if packed {
            curios_wasm::Instr::ArrayGetU {
                type_name: rope.payload.clone(),
            }
        } else {
            curios_wasm::Instr::ArrayGet {
                type_name: rope.payload.clone(),
            }
        };

        let result = if packed {
            i32_val.clone()
        } else {
            Table::top_type(true)
        };

        let of_a_version = match &rope.version {
            Some(version) => wasm![
                rope.is(&r, Shape::Version),
                when(read_version(rope, version, [&r, &i, &p, &v, &e], &get_elem)),
            ],
            None => vec![],
        };
        let instrs = vec![
            // The eager bounds trap. A leaf would trap in the engine on its own payload, but a *view* reads `base.payload[offset + i]`, and a position past the window is a position the base array still holds — so without this a read past the end answers a neighbouring element instead of refusing. What makes every read well-placed is the proof its caller discharged; this is the backstop for a wrong erasure or a wrong checker, and what makes the two carriers' reads agree.
            get(&i),
            get(&r),
            field_get(&rope.base, &rope.len_field),
            curios_wasm::Instr::I32GeU,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("bounds"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: self.table.refuse_instrs(curios_cps::Panic::OutOfBounds),
                else_instructions: vec![],
            },
            get(&i),
            set(&j),
            get(&r),
            field_get(&rope.base, &rope.tag_field),
            curios_wasm::Instr::I32Eqz,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("leaf"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    get(&r),
                    cast(&rope.leaf),
                    field_get(&rope.leaf, &rope.payload_field),
                    set(&p),
                ],
                // A leaf is asked for first, so its read pays for no version.
                else_instructions: wasm![
                    of_a_version,
                    rope.is(&r, Shape::View),
                    curios_wasm::Instr::If {
                        label_name: curios_wasm::LabelName::from("view"),
                        block_type: curios_wasm::BlockType::Empty,
                        then_instructions: vec![
                            get(&r),
                            cast(&rope.view),
                            field_get(&rope.view, &rope.offset_field),
                            get(&i),
                            curios_wasm::Instr::I32Add,
                            set(&j),
                            get(&r),
                            cast(&rope.view),
                            field_get(&rope.view, &rope.base_field),
                            set(&sb),
                            get(&sb),
                            field_get(&rope.base, &rope.tag_field),
                            curios_wasm::Instr::I32Eqz,
                            curios_wasm::Instr::If {
                                label_name: curios_wasm::LabelName::from("view_base"),
                                block_type: curios_wasm::BlockType::Empty,
                                then_instructions: vec![
                                    get(&sb),
                                    cast(&rope.leaf),
                                    field_get(&rope.leaf, &rope.payload_field),
                                    set(&p),
                                ],
                                else_instructions: vec![
                                    get(&sb),
                                    cast(&rope.node),
                                    field_get(&rope.node, &rope.cache_field),
                                    set(&p),
                                ],
                            },
                        ],
                        else_instructions: vec![
                            get(&r),
                            cast(&rope.node),
                            field_get(&rope.node, &rope.cache_field),
                            set(&p),
                            get(&p),
                            curios_wasm::Instr::RefIsNull,
                            curios_wasm::Instr::If {
                                label_name: curios_wasm::LabelName::from("settle"),
                                block_type: curios_wasm::BlockType::Empty,
                                then_instructions: Self::unflattened_read_instrs(
                                    rope,
                                    &force_func,
                                    &func_name,
                                    [&r, &i, &j, &p, &sb],
                                ),
                                else_instructions: vec![],
                            },
                        ],
                    },
                ],
            },
            get(&p),
            get(&j),
            get_elem,
        ];

        self.add_helper(
            func_name,
            vec![(r, concrete_val(rope.base.clone(), false)), (i, i32_val)],
            result,
            locals,
            instrs,
        );
    }

    /// `$<carrier>/resolve (ref <base>) -> (ref null <payload>, i32, i32)`: where a rope's run already lies flat, without forcing anything — its payload, the run's length and where the run starts in that payload — for a read that keeps the run it last resolved. A leaf answers its own payload from zero, a flattened node its cache, and a view its base's payload, which is flat, at its offset; a node never flattened answers a null payload, and the reader takes the shared `read` helper instead. A list's version is never asked of it: the read tells one by its type, and loads the payload off it.
    ///
    /// The length is the run's `len`, never the payload's, which may hold room past it ([A flattening extends the payload its first piece wrote last](../README.md#a-flattening-extends-the-payload-its-first-piece-wrote-last)).
    pub fn emit_resolve_func(&mut self, rope: &RopeData, func_name: curios_wasm::FuncName) {
        let r = curios_wasm::LocalName::from("r");
        let base = curios_wasm::LocalName::from("base");
        let answer = |payload: Vec<curios_wasm::Instr>, start: Vec<curios_wasm::Instr>| {
            wasm![
                payload,
                get(&r),
                field_get(&rope.base, &rope.len_field),
                start,
                curios_wasm::Instr::Return,
            ]
        };
        let instrs = wasm![
            rope.is(&r, Shape::Leaf),
            when(answer(
                wasm![
                    get(&r),
                    cast(&rope.leaf),
                    field_get(&rope.leaf, &rope.payload_field)
                ],
                wasm![i32_const(0)],
            )),
            rope.is(&r, Shape::Node),
            when(answer(
                wasm![
                    get(&r),
                    cast(&rope.node),
                    field_get(&rope.node, &rope.cache_field)
                ],
                wasm![i32_const(0)],
            )),
            // A view, whose base is flat: a leaf or a flattened node.
            get(&r),
            cast(&rope.view),
            field_get(&rope.view, &rope.base_field),
            tee(&base),
            field_get(&rope.base, &rope.tag_field),
            curios_wasm::Instr::I32Eqz,
            either(
                concrete_val(rope.payload.clone(), true),
                wasm![
                    get(&base),
                    cast(&rope.leaf),
                    field_get(&rope.leaf, &rope.payload_field)
                ],
                wasm![
                    get(&base),
                    cast(&rope.node),
                    field_get(&rope.node, &rope.cache_field)
                ],
            ),
            get(&r),
            field_get(&rope.base, &rope.len_field),
            get(&r),
            cast(&rope.view),
            field_get(&rope.view, &rope.offset_field),
        ];

        declare_helper(
            self.module,
            func_name,
            Scope {
                params: vec![(r, concrete_val(rope.base.clone(), false))],
                locals: vec![(base, concrete_val(rope.base.clone(), true))],
            },
            [
                concrete_val(rope.payload.clone(), true),
                i32_type(),
                i32_type(),
            ],
            instrs,
        );
    }

    /// `$list/bytes/force (ref $rope/list) -> (ref $elems)`: force the outer rope, then take every element exact through `$bytes/exact` into a *fresh* payload of the run's length (the shallow force of a leaf answers its live payload, which must not be element-rewritten in place).
    pub fn emit_list_bytes_force_func(&mut self, func_name: curios_wasm::FuncName) {
        let elems = self.table.elems_type();
        let list = self.table.list_rope();

        let box_func = self.table.bytes_box_func();
        let exact_func = self.table.bytes_exact_func();

        let r = curios_wasm::LocalName::from("r");
        let flat = curios_wasm::LocalName::from("flat");
        let fresh = curios_wasm::LocalName::from("fresh");
        let idx = curios_wasm::LocalName::from("idx");
        let count = curios_wasm::LocalName::from("count");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let locals = vec![
            (flat.clone(), concrete_val(elems.clone(), true)),
            (fresh.clone(), concrete_val(elems.clone(), true)),
            (idx.clone(), i32_val.clone()),
            (count.clone(), i32_val),
        ];

        let loop_label = curios_wasm::LabelName::from("fill");
        let done_label = curios_wasm::LabelName::from("done");

        let instrs = vec![
            get(&r),
            curios_wasm::Instr::Call {
                func_name: self.table.list_force_func(),
            },
            set(&flat),
            get(&r),
            field_get(&list.base, &list.len_field),
            set(&count),
            get(&count),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: elems.clone(),
            },
            set(&fresh),
            curios_wasm::Instr::Block {
                label_name: done_label.clone(),
                block_type: curios_wasm::BlockType::Empty,
                instructions: vec![curios_wasm::Instr::Loop {
                    label_name: loop_label.clone(),
                    block_type: curios_wasm::BlockType::Empty,
                    instructions: vec![
                        get(&idx),
                        get(&count),
                        curios_wasm::Instr::I32GeU,
                        curios_wasm::Instr::BrIf {
                            label_name: done_label,
                        },
                        get(&fresh),
                        get(&idx),
                        get(&flat),
                        get(&idx),
                        curios_wasm::Instr::ArrayGet {
                            type_name: elems.clone(),
                        },
                        // An element is small-canonical, so an immediate is boxed before the deep force — the box is a cast plus the materialisation.
                        curios_wasm::Instr::Call {
                            func_name: box_func,
                        },
                        curios_wasm::Instr::Call {
                            func_name: exact_func,
                        },
                        curios_wasm::Instr::ArraySet {
                            type_name: elems.clone(),
                        },
                        get(&idx),
                        curios_wasm::Instr::I32Const { value: 1 },
                        curios_wasm::Instr::I32Add,
                        set(&idx),
                        curios_wasm::Instr::Br {
                            label_name: loop_label,
                        },
                    ],
                }],
            },
            get(&fresh),
            curios_wasm::Instr::RefAsNonNull,
        ];

        self.add_helper(
            func_name,
            vec![(r, concrete_val(self.table.list_rope_type(), false))],
            concrete_val(elems, false),
            locals,
            instrs,
        );
    }

    /// `$bytes/eql (ref $rope/bytes, ref $rope/bytes) -> i32`.
    ///
    /// ```wat
    /// if l.len != r.len → 0            ;; rope lengths answer without forcing
    /// lb := force(l); rb := force(r)
    /// loop:
    ///   if i ≥ l.len → 1               ;; every byte of the run matched
    ///   if lb[i] != rb[i] → 0
    ///   i += 1
    /// ```
    pub fn emit_eql_func(
        &mut self,
        rope: &RopeData,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let l = curios_wasm::LocalName::from("l");
        let r = curios_wasm::LocalName::from("r");
        let lb = curios_wasm::LocalName::from("lb");
        let rb = curios_wasm::LocalName::from("rb");
        let i = curios_wasm::LocalName::from("i");
        let eq = curios_wasm::LocalName::from("eq");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let locals = vec![
            (lb.clone(), concrete_val(rope.payload.clone(), true)),
            (rb.clone(), concrete_val(rope.payload.clone(), true)),
            (i.clone(), i32_val.clone()),
            (eq.clone(), i32_val.clone()),
        ];

        let done = curios_wasm::LabelName::from("done");
        let bytes = curios_wasm::LabelName::from("bytes");

        let loop_instrs = vec![
            // Every byte of the run matched: eq = 1, exit.
            get(&i),
            get(&l),
            field_get(&rope.base, &rope.len_field),
            curios_wasm::Instr::I32GeU,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("hit"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![
                    curios_wasm::Instr::I32Const { value: 1 },
                    set(&eq),
                    curios_wasm::Instr::Br {
                        label_name: done.clone(),
                    },
                ],
                else_instructions: vec![],
            },
            // Mismatch: exit with eq still 0.
            get(&lb),
            get(&i),
            curios_wasm::Instr::ArrayGetU {
                type_name: rope.payload.clone(),
            },
            get(&rb),
            get(&i),
            curios_wasm::Instr::ArrayGetU {
                type_name: rope.payload.clone(),
            },
            curios_wasm::Instr::I32Ne,
            curios_wasm::Instr::BrIf {
                label_name: done.clone(),
            },
            get(&i),
            curios_wasm::Instr::I32Const { value: 1 },
            curios_wasm::Instr::I32Add,
            set(&i),
            curios_wasm::Instr::Br {
                label_name: bytes.clone(),
            },
        ];

        let instrs = vec![
            curios_wasm::Instr::Block {
                label_name: done.clone(),
                block_type: curios_wasm::BlockType::Empty,
                instructions: vec![
                    get(&l),
                    field_get(&rope.base, &rope.len_field),
                    get(&r),
                    field_get(&rope.base, &rope.len_field),
                    curios_wasm::Instr::I32Ne,
                    curios_wasm::Instr::BrIf { label_name: done },
                    get(&l),
                    curios_wasm::Instr::Call {
                        func_name: force_func.clone(),
                    },
                    set(&lb),
                    get(&r),
                    curios_wasm::Instr::Call {
                        func_name: force_func,
                    },
                    set(&rb),
                    curios_wasm::Instr::Loop {
                        label_name: bytes,
                        block_type: curios_wasm::BlockType::Empty,
                        instructions: loop_instrs,
                    },
                ],
            },
            get(&eq),
        ];

        self.add_helper(
            func_name,
            vec![
                (l, concrete_val(rope.base.clone(), false)),
                (r, concrete_val(rope.base.clone(), false)),
            ],
            i32_val,
            locals,
            instrs,
        );
    }

    /// `$bytes/replicate (i32 count) (i32 atom) -> (ref $rope/bytes)`: `count` copies of one byte, as one flat leaf.
    ///
    /// No loop: `array.new` is the fill, every slot the byte.
    pub fn emit_replicate_func(&mut self, func_name: curios_wasm::FuncName) {
        let rope = self.table.bytes_rope();

        let count = curios_wasm::LocalName::from("count");
        let atom = curios_wasm::LocalName::from("atom");
        let out = curios_wasm::LocalName::from("out");

        let locals = vec![(out.clone(), concrete_val(rope.payload.clone(), true))];

        let mut instrs = vec![
            get(&atom),
            get(&count),
            curios_wasm::Instr::ArrayNew {
                type_name: rope.payload.clone(),
            },
            set(&out),
        ];

        // A fresh leaf over the filled payload, at the count it was asked for.
        instrs.extend([
            Shape::Leaf.tag(),
            get(&count),
            get(&out),
            curios_wasm::Instr::RefAsNonNull,
            curios_wasm::Instr::StructNew {
                type_name: rope.leaf.clone(),
            },
        ]);

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        self.add_helper(
            func_name,
            vec![(count, i32_val.clone()), (atom, i32_val)],
            concrete_val(rope.base, false),
            locals,
            instrs,
        );
    }

    /// `$list/map (ref $rope/list, ref $envr/1) -> (ref $rope/list)`.
    ///
    /// ```wat
    /// selems := force(src); count := src.len
    /// out    := array.new_default <payload> count
    /// loop: while i < count, out[i] := f(selems[i]), i += 1
    /// leaf { tag 0, count, out }
    /// ```
    ///
    /// `f` is a unary closure `(A) -> B`, called by the arity-1 convention: the environment as the self argument, the table index from its special field.
    pub fn emit_map_func(
        &mut self,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let rope = self.table.list_rope();
        let envr_type = self.table.find_envr_type(1);
        let clsr_type = self.table.find_clsr_type(1);
        let special_field = self.table.special_field();

        let src = curios_wasm::LocalName::from("src");
        let f = curios_wasm::LocalName::from("f");
        let selems = curios_wasm::LocalName::from("selems");
        let out = curios_wasm::LocalName::from("out");
        let count = curios_wasm::LocalName::from("count");
        let i = curios_wasm::LocalName::from("i");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let locals = vec![
            (selems.clone(), concrete_val(rope.payload.clone(), true)),
            (out.clone(), concrete_val(rope.payload.clone(), true)),
            (count.clone(), i32_val.clone()),
            (i.clone(), i32_val),
        ];

        let step = curios_wasm::LabelName::from("step");
        let slots = curios_wasm::LabelName::from("slots");

        // out[i] = f(selems[i]); i += 1
        let step_instrs = vec![
            get(&out),
            get(&i),
            get(&f),
            get(&selems),
            get(&i),
            curios_wasm::Instr::ArrayGet {
                type_name: rope.payload.clone(),
            },
            curios_wasm::Instr::RefAsNonNull,
            get(&f),
            field_get(&envr_type, &special_field),
            curios_wasm::Instr::CallIndirect {
                table_name: self.table.clsr_table(1),
                type_name: clsr_type,
            },
            curios_wasm::Instr::ArraySet {
                type_name: rope.payload.clone(),
            },
            get(&i),
            curios_wasm::Instr::I32Const { value: 1 },
            curios_wasm::Instr::I32Add,
            set(&i),
            curios_wasm::Instr::Br {
                label_name: slots.clone(),
            },
        ];

        let instrs = vec![
            get(&src),
            curios_wasm::Instr::Call {
                func_name: force_func,
            },
            set(&selems),
            get(&src),
            field_get(&rope.base, &rope.len_field),
            set(&count),
            get(&count),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: rope.payload.clone(),
            },
            set(&out),
            curios_wasm::Instr::Loop {
                label_name: slots,
                block_type: curios_wasm::BlockType::Empty,
                instructions: vec![
                    get(&i),
                    get(&count),
                    curios_wasm::Instr::I32LtU,
                    curios_wasm::Instr::If {
                        label_name: step,
                        block_type: curios_wasm::BlockType::Empty,
                        then_instructions: step_instrs,
                        else_instructions: vec![],
                    },
                ],
            },
            // A fresh leaf over the filled payload.
            Shape::Leaf.tag(),
            get(&count),
            get(&out),
            curios_wasm::Instr::RefAsNonNull,
            curios_wasm::Instr::StructNew {
                type_name: rope.leaf.clone(),
            },
        ];

        self.add_helper(
            func_name,
            vec![
                (src, concrete_val(rope.base.clone(), false)),
                (f, concrete_val(envr_type, false)),
            ],
            concrete_val(rope.base, false),
            locals,
            instrs,
        );
    }

    /// `$bytes/box (ref null any) -> (ref $rope/bytes)`: a small-canonical packed value as a rope. An immediate — the length in the top 2 payload bits over up to 3 bytes, LSB-first — is materialised into a fresh exact leaf, its array made with the bytes in it by an arm for each length; anything else casts to the rope it must be, trapping on null as a bare cast would.
    pub fn emit_box_func(&mut self, func_name: curios_wasm::FuncName) {
        let layout = ImmediateLayout::new();
        let rope = self.table.bytes_rope();
        let r = curios_wasm::LocalName::from("r");
        let v = curios_wasm::LocalName::from("v");
        let len = curios_wasm::LocalName::from("len");

        let of_length = |length: i32| {
            let mut instrs = (0..length)
                .flat_map(|index| layout.byte_instrs(&v, index))
                .collect::<Vec<_>>();
            instrs.push(curios_wasm::Instr::ArrayNewFixed {
                type_name: rope.payload.clone(),
                length: length as u32,
            });
            instrs
        };
        // One arm a length, the shortest asked first and the empty run last.
        let payload = (1..=layout.envelope)
            .rev()
            .fold(of_length(0), |longer, length| {
                wasm![
                    get(&len),
                    i32_const(length),
                    curios_wasm::Instr::I32Eq,
                    either(
                        concrete_val(rope.payload.clone(), false),
                        of_length(length),
                        longer,
                    ),
                ]
            });

        let instrs = wasm![
            get(&r),
            curios_wasm::Instr::RefTest {
                ref_type: Table::int_type(),
            },
            when(wasm![
                get(&r),
                curios_wasm::Instr::RefCast {
                    ref_type: Table::int_type(),
                },
                curios_wasm::Instr::I31GetU,
                tee(&v),
                i32_const(layout.len_shift),
                curios_wasm::Instr::I32ShrU,
                set(&len),
                Shape::Leaf.tag(),
                get(&len),
                payload,
                curios_wasm::Instr::StructNew {
                    type_name: rope.leaf.clone(),
                },
                curios_wasm::Instr::Return,
            ]),
            get(&r),
            self.table.enter(&rope.base, false),
        ];

        self.add_helper(
            func_name,
            vec![(r, Table::top_type(true))],
            concrete_val(rope.base.clone(), false),
            vec![(v.clone(), i32_type()), (len, i32_type())],
            instrs,
        );
    }

    /// `$bytes/push (ref $rope/bytes, i32) -> (ref $rope/bytes)`: a run with one byte after it.
    ///
    /// ```wat
    /// n := r.len + 1                          ;; refused past the length bound
    /// if n <= SHORT_RUN:
    ///   out := array.new_default $bytes n
    ///   out[0..] <- r; out[n - 1] := b
    ///   return leaf{n, out}
    /// node{n, r, leaf{1, [b]}}
    /// ```
    pub fn emit_push_func(
        &mut self,
        func_name: curios_wasm::FuncName,
        resolve_func: curios_wasm::FuncName,
    ) {
        let rope = self.table.bytes_rope();
        let mut scope = Scope::default();
        let r = scope.param("r", concrete_val(rope.base.clone(), false));
        let b = scope.param("b", i32_type());
        let n = scope.local("n", i32_type());
        let wide = scope.local("wide", i64_type());
        let copy = ShortCopy::new(&rope, &mut scope, resolve_func);

        let len = wasm![get(&r), field_get(&rope.base, &rope.len_field)];
        let instrs = wasm![
            self.table
                .length_sum_instrs(len.clone(), vec![i32_const(1)], &wide),
            tee(&n),
            i32_const(SHORT_RUN),
            curios_wasm::Instr::I32LeU,
            when(wasm![
                copy.open(&n),
                copy.rope(vec![get(&r)], len.clone(), vec![i32_const(0)]),
                copy.byte(len, vec![get(&b)]),
                copy.close(&n),
            ]),
            Shape::Node.tag(),
            get(&n),
            get(&r),
            Shape::Leaf.tag(),
            i32_const(1),
            get(&b),
            curios_wasm::Instr::ArrayNewFixed {
                type_name: rope.payload.clone(),
                length: 1,
            },
            curios_wasm::Instr::StructNew {
                type_name: rope.leaf.clone(),
            },
            null(&rope.payload),
            null(&rope.room),
            curios_wasm::Instr::StructNew {
                type_name: rope.node.clone(),
            },
        ];

        declare_helper(
            self.module,
            func_name,
            scope,
            [concrete_val(rope.base, false)],
            instrs,
        );
    }

    /// `$bytes/join (ref any, ref any) -> (ref any)`: two packed values, one after the other. A side that is empty answers the other as it stands; the call sites join by arithmetic what an immediate holds, so whatever else comes here is past the envelope, and needs no normalising.
    ///
    /// ```wat
    /// ll, rl := the lengths of l and r
    /// if ll == 0 → r
    /// if rl == 0 → l
    /// n := ll + rl                            ;; refused past the length bound
    /// if n <= SHORT_RUN:
    ///   out := array.new_default $bytes n
    ///   out[0..] <- l; out[ll..] <- r         ;; an immediate's bytes are written out of its word
    ///   return leaf{n, out}
    /// node{n, box(l), box(r)}
    /// ```
    pub fn emit_join_func(
        &mut self,
        func_name: curios_wasm::FuncName,
        box_func: curios_wasm::FuncName,
        resolve_func: curios_wasm::FuncName,
    ) {
        let layout = ImmediateLayout::new();
        let rope = self.table.bytes_rope();
        let mut scope = Scope::default();
        let l = scope.param("l", Table::top_type(false));
        let r = scope.param("r", Table::top_type(false));
        let ll = scope.local("ll", i32_type());
        let rl = scope.local("rl", i32_type());
        let n = scope.local("n", i32_type());
        let v = scope.local("v", i32_type());
        let wide = scope.local("wide", i64_type());
        let copy = ShortCopy::new(&rope, &mut scope, resolve_func);

        let is_immediate = |of: &curios_wasm::LocalName| {
            wasm![
                get(of),
                curios_wasm::Instr::RefTest {
                    ref_type: Table::int_type(),
                },
            ]
        };
        let word = |of: &curios_wasm::LocalName| {
            wasm![
                get(of),
                curios_wasm::Instr::RefCast {
                    ref_type: Table::int_type(),
                },
                curios_wasm::Instr::I31GetU,
            ]
        };
        let as_rope =
            |of: &curios_wasm::LocalName| wasm![get(of), self.table.enter(&rope.base, false)];
        let len = |of: &curios_wasm::LocalName| {
            wasm![
                is_immediate(of),
                either(
                    i32_type(),
                    wasm![
                        word(of),
                        i32_const(layout.len_shift),
                        curios_wasm::Instr::I32ShrU,
                    ],
                    wasm![as_rope(of), field_get(&rope.base, &rope.len_field)],
                ),
            ]
        };
        let answers = |empty: &curios_wasm::LocalName, other: &curios_wasm::LocalName| {
            wasm![
                get(empty),
                curios_wasm::Instr::I32Eqz,
                when(vec![get(other), curios_wasm::Instr::Return]),
            ]
        };
        // An immediate's bytes, each written where its length says it is occupied.
        let unpacked = |of: &curios_wasm::LocalName,
                        len: &curios_wasm::LocalName,
                        at: &[curios_wasm::Instr]| {
            let mut instrs = wasm![word(of), set(&v)];
            for index in 0..layout.slots() {
                instrs.extend(wasm![
                    get(len),
                    i32_const(index),
                    curios_wasm::Instr::I32GtU,
                    when(copy.byte(
                        wasm![at.to_vec(), i32_const(index), curios_wasm::Instr::I32Add],
                        layout.byte_instrs(&v, index),
                    )),
                ]);
            }
            instrs
        };
        let copied = |of: &curios_wasm::LocalName,
                      len: &curios_wasm::LocalName,
                      at: Vec<curios_wasm::Instr>| {
            wasm![
                is_immediate(of),
                branch(
                    unpacked(of, len, &at),
                    copy.rope(as_rope(of), vec![get(len)], at),
                ),
            ]
        };

        let instrs = wasm![
            len(&l),
            set(&ll),
            answers(&ll, &r),
            len(&r),
            set(&rl),
            answers(&rl, &l),
            self.table
                .length_sum_instrs(vec![get(&ll)], vec![get(&rl)], &wide),
            tee(&n),
            i32_const(SHORT_RUN),
            curios_wasm::Instr::I32LeU,
            when(wasm![
                copy.open(&n),
                copied(&l, &ll, vec![i32_const(0)]),
                copied(&r, &rl, vec![get(&ll)]),
                copy.close(&n),
            ]),
            Shape::Node.tag(),
            get(&n),
            get(&l),
            call(&box_func),
            get(&r),
            call(&box_func),
            null(&rope.payload),
            null(&rope.room),
            curios_wasm::Instr::StructNew {
                type_name: rope.node.clone(),
            },
        ];

        declare_helper(
            self.module,
            func_name,
            scope,
            [Table::top_type(false)],
            instrs,
        );
    }

    /// `$bytes/norm (ref $rope/bytes) -> (ref any)`: the canonical form of a packed rope — inside its envelope it packs into the i31, and anything longer answers itself. Called at every producer's exit, which is what makes a mixed-representation pair unrepresentable and the immediate equality one instruction.
    pub fn emit_norm_func(
        &mut self,
        func_name: curios_wasm::FuncName,
        force_func: curios_wasm::FuncName,
    ) {
        let layout = ImmediateLayout::new();
        let (len_shift, slots, envelope) = (layout.len_shift, layout.slots(), layout.envelope);
        let rope = self.table.bytes_rope();
        let r = curios_wasm::LocalName::from("r");
        let p = curios_wasm::LocalName::from("p");
        let len = curios_wasm::LocalName::from("len");
        let v = curios_wasm::LocalName::from("v");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let locals = vec![
            (p.clone(), concrete_val(rope.payload.clone(), true)),
            (len.clone(), i32_val.clone()),
            (v.clone(), i32_val),
        ];

        // v |= p[i] << 8i, for each payload byte the length says is occupied.
        let or_byte = |index: i32| {
            let mut body = vec![
                get(&v),
                get(&p),
                curios_wasm::Instr::I32Const { value: index },
                curios_wasm::Instr::ArrayGetU {
                    type_name: rope.payload.clone(),
                },
            ];
            if index != 0 {
                body.push(curios_wasm::Instr::I32Const { value: index * 8 });
                body.push(curios_wasm::Instr::I32Shl);
            }
            body.push(curios_wasm::Instr::I32Or);
            body.push(set(&v));
            vec![
                get(&len),
                curios_wasm::Instr::I32Const { value: index },
                curios_wasm::Instr::I32GtU,
                curios_wasm::Instr::If {
                    label_name: curios_wasm::LabelName::from("occupied"),
                    block_type: curios_wasm::BlockType::Empty,
                    then_instructions: body,
                    else_instructions: vec![],
                },
            ]
        };

        let mut instrs = vec![
            get(&r),
            field_get(&rope.base, &rope.len_field),
            set(&len),
            get(&len),
            curios_wasm::Instr::I32Const { value: envelope },
            curios_wasm::Instr::I32GtU,
            curios_wasm::Instr::If {
                label_name: curios_wasm::LabelName::from("wide"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: vec![get(&r), curios_wasm::Instr::Return],
                else_instructions: vec![],
            },
            get(&r),
            curios_wasm::Instr::Call {
                func_name: force_func,
            },
            set(&p),
            get(&len),
            curios_wasm::Instr::I32Const { value: len_shift },
            curios_wasm::Instr::I32Shl,
            set(&v),
        ];
        for index in 0..slots {
            instrs.extend(or_byte(index));
        }
        instrs.extend([get(&v), curios_wasm::Instr::RefI31]);

        self.add_helper(
            func_name,
            vec![(r, concrete_val(rope.base.clone(), false))],
            Table::top_type(false),
            locals,
            instrs,
        );
    }

    /// `$<carrier>/embed (ref <payload>) -> (ref <base>)`: one fresh leaf.
    pub fn emit_embed_func(&mut self, rope: &RopeData, func_name: curios_wasm::FuncName) {
        let b = curios_wasm::LocalName::from("b");

        let instrs = vec![
            Shape::Leaf.tag(),
            get(&b),
            curios_wasm::Instr::ArrayLen,
            get(&b),
            curios_wasm::Instr::StructNew {
                type_name: rope.leaf.clone(),
            },
        ];

        self.add_helper(
            func_name,
            vec![(b, concrete_val(rope.payload.clone(), false))],
            concrete_val(rope.base.clone(), false),
            vec![],
            instrs,
        );
    }

    /// `$list/<leaf>/to_<payload> (ref $rope/list) -> (ref $<payload>)`: a list of scalars as a host reads it, one flat element per value. The list is forced to its elements and each is narrowed as a host argument of its type is — a `Nat` or `Int` into `$longs`, read off its i31 and widened or handed to its wire helper, which refuses one past the wire — and a `Bool` into `$words`, as its word.
    pub fn emit_scalars_force_func(&mut self, leaf: ScalarLeaf, func_name: curios_wasm::FuncName) {
        let rope = self.table.list_rope();
        let payload = self.table.scalars_type(leaf);
        let r = curios_wasm::LocalName::from("r");
        let elems = curios_wasm::LocalName::from("elems");
        let out = curios_wasm::LocalName::from("out");
        let i = curios_wasm::LocalName::from("i");
        let x = curios_wasm::LocalName::from("x");
        let i31 = || curios_wasm::Instr::RefCast {
            ref_type: Table::int_type(),
        };

        let number = |wire: BigHelper| {
            vec![
                get(&x),
                curios_wasm::Instr::RefTest {
                    ref_type: Table::int_type(),
                },
                either(
                    curios_wasm::ValType::Num(curios_wasm::NumType::I64),
                    vec![
                        get(&x),
                        i31(),
                        curios_wasm::Instr::I31GetS,
                        curios_wasm::Instr::I64ExtendI32S,
                    ],
                    vec![get(&x), call(&self.table.big_func(wire))],
                ),
            ]
        };
        let narrow = match leaf {
            ScalarLeaf::Bool => vec![get(&x), i31(), curios_wasm::Instr::I31GetS],
            ScalarLeaf::Flt => iter::once(get(&x))
                .chain(self.table.flt_read_instrs())
                .collect(),
            ScalarLeaf::Nat => number(BigHelper::NatWire),
            ScalarLeaf::Int => number(BigHelper::IntWire),
        };

        let body = [
            get(&out),
            get(&i),
            get(&elems),
            get(&i),
            curios_wasm::Instr::ArrayGet {
                type_name: rope.payload.clone(),
            },
            set(&x),
        ]
        .into_iter()
        .chain(narrow)
        .chain([curios_wasm::Instr::ArraySet {
            type_name: payload.clone(),
        }])
        .collect();

        let length = vec![get(&r), field_get(&rope.base, &rope.len_field)];
        let instrs = [get(&r), call(&self.table.list_force_func()), set(&elems)]
            .into_iter()
            .chain(length.clone())
            .chain([
                curios_wasm::Instr::ArrayNewDefault {
                    type_name: payload.clone(),
                },
                set(&out),
            ])
            .chain(each(&i, length, body))
            .chain([get(&out), curios_wasm::Instr::RefAsNonNull])
            .collect();

        self.add_helper(
            func_name,
            vec![(r, concrete_val(rope.base.clone(), false))],
            concrete_val(payload.clone(), false),
            vec![
                (elems, concrete_val(rope.payload.clone(), true)),
                (out, concrete_val(payload, true)),
                (i, curios_wasm::ValType::Num(curios_wasm::NumType::I32)),
                (x, Table::top_type(true)),
            ],
            instrs,
        );
    }

    /// `$list/<leaf>/of_<payload> (ref $<payload>) -> (ref $rope/list)`: a host's list of scalars back as a list, each element boxed as a value a list holds is, by `Table::box_word_instrs` or, of an `Flt`, by `box_instrs` into a fresh payload the list's own embed places in a leaf.
    pub fn emit_scalars_embed_func(&mut self, leaf: ScalarLeaf, func_name: curios_wasm::FuncName) {
        let rope = self.table.list_rope();
        let payload = self.table.scalars_type(leaf);
        let w = curios_wasm::LocalName::from("w");
        let elems = curios_wasm::LocalName::from("elems");
        let i = curios_wasm::LocalName::from("i");
        // A lone `Flt` stays the number it crossed as, and one a list holds is boxed as any value a list holds is.
        let boxed = match leaf {
            ScalarLeaf::Flt => box_instrs(&curios_cps::Repr::Flt, self.table),
            ScalarLeaf::Nat | ScalarLeaf::Int | ScalarLeaf::Bool => {
                self.table.box_word_instrs(leaf.scalar())
            }
        };

        let body = [
            get(&elems),
            get(&i),
            get(&w),
            get(&i),
            curios_wasm::Instr::ArrayGet {
                type_name: payload.clone(),
            },
        ]
        .into_iter()
        .chain(boxed)
        .chain([curios_wasm::Instr::ArraySet {
            type_name: rope.payload.clone(),
        }])
        .collect();

        let instrs = [
            get(&w),
            curios_wasm::Instr::ArrayLen,
            curios_wasm::Instr::ArrayNewDefault {
                type_name: rope.payload.clone(),
            },
            set(&elems),
        ]
        .into_iter()
        .chain(each(&i, vec![get(&w), curios_wasm::Instr::ArrayLen], body))
        .chain([
            get(&elems),
            curios_wasm::Instr::RefAsNonNull,
            call(&self.table.list_embed_func()),
        ])
        .collect();

        self.add_helper(
            func_name,
            vec![(w, concrete_val(payload, false))],
            concrete_val(rope.base.clone(), false),
            vec![
                (elems, concrete_val(rope.payload.clone(), true)),
                (i, curios_wasm::ValType::Num(curios_wasm::NumType::I32)),
            ],
            instrs,
        );
    }

    /// `$list/bytes/embed (ref $elems) -> (ref $rope/list)`: embed each raw `$bytes` element into a `$rope/bytes/leaf` in place — the host-built array is fresh, nothing else aliases it — then embed the outer array into a `$rope/list/leaf`. Each element leaf is as long as its payload, exactly as the one `$bytes/embed` makes of a bare payload.
    pub fn emit_list_bytes_embed_func(&mut self, func_name: curios_wasm::FuncName) {
        let elems = self.table.elems_type();
        let rope = self.table.bytes_rope();
        let list = self.table.list_rope();

        let norm_func = self.table.bytes_norm_func();

        let e = curios_wasm::LocalName::from("e");
        let idx = curios_wasm::LocalName::from("idx");
        let count = curios_wasm::LocalName::from("count");
        let bytes = curios_wasm::LocalName::from("bytes");

        let i32_val = curios_wasm::ValType::Num(curios_wasm::NumType::I32);
        let locals = vec![
            (idx.clone(), i32_val.clone()),
            (count.clone(), i32_val),
            (bytes.clone(), concrete_val(rope.payload.clone(), true)),
        ];

        let loop_label = curios_wasm::LabelName::from("fill");
        let done_label = curios_wasm::LabelName::from("done");

        // The leaf's length field is the payload's byte count.
        let leaf_len = vec![get(&bytes), curios_wasm::Instr::ArrayLen];

        let step = [
            get(&idx),
            get(&count),
            curios_wasm::Instr::I32GeU,
            curios_wasm::Instr::BrIf {
                label_name: done_label.clone(),
            },
            get(&e),
            get(&idx),
            curios_wasm::Instr::ArrayGet {
                type_name: elems.clone(),
            },
            cast(&rope.payload),
            set(&bytes),
            get(&e),
            get(&idx),
            Shape::Leaf.tag(),
        ]
        .into_iter()
        .chain(leaf_len)
        .chain([
            get(&bytes),
            curios_wasm::Instr::RefAsNonNull,
            curios_wasm::Instr::StructNew {
                type_name: rope.leaf.clone(),
            },
            // A host-built element enters the guest world canonical: a small `Bytes` becomes the i31 here.
            curios_wasm::Instr::Call {
                func_name: norm_func,
            },
            curios_wasm::Instr::ArraySet {
                type_name: elems.clone(),
            },
            get(&idx),
            curios_wasm::Instr::I32Const { value: 1 },
            curios_wasm::Instr::I32Add,
            set(&idx),
            curios_wasm::Instr::Br {
                label_name: loop_label.clone(),
            },
        ])
        .collect::<Vec<_>>();

        let instrs = vec![
            get(&e),
            curios_wasm::Instr::ArrayLen,
            set(&count),
            curios_wasm::Instr::Block {
                label_name: done_label,
                block_type: curios_wasm::BlockType::Empty,
                instructions: vec![curios_wasm::Instr::Loop {
                    label_name: loop_label,
                    block_type: curios_wasm::BlockType::Empty,
                    instructions: step,
                }],
            },
            Shape::Leaf.tag(),
            get(&count),
            get(&e),
            curios_wasm::Instr::StructNew {
                type_name: list.leaf.clone(),
            },
        ];

        self.add_helper(
            func_name,
            vec![(e, concrete_val(elems, false))],
            concrete_val(list.base.clone(), false),
            locals,
            instrs,
        );
    }
}

/// A short run of bytes being written into one leaf: the array it is written into, and where the rope being copied has its bytes.
struct ShortCopy {
    rope: RopeData,
    resolve_func: curios_wasm::FuncName,
    out: curios_wasm::LocalName,
    payload: curios_wasm::LocalName,
    start: curios_wasm::LocalName,
}

impl ShortCopy {
    fn new(rope: &RopeData, scope: &mut Scope, resolve_func: curios_wasm::FuncName) -> Self {
        Self {
            rope: rope.clone(),
            resolve_func,
            out: scope.local("out", concrete_val(rope.payload.clone(), true)),
            payload: scope.local("payload", concrete_val(rope.payload.clone(), true)),
            start: scope.local("start", i32_type()),
        }
    }

    /// The array for a run of the length in `n`.
    fn open(&self, n: &curios_wasm::LocalName) -> Vec<curios_wasm::Instr> {
        wasm![
            get(n),
            curios_wasm::Instr::ArrayNewDefault {
                type_name: self.rope.payload.clone(),
            },
            set(&self.out),
        ]
    }

    /// The `len` bytes of the rope `of` pushes, copied in from `at` on. It lies flat, a leaf or a view: a node is made of a run past [`SHORT_RUN`] alone, and no part of a short run is one.
    fn rope(
        &self,
        of: Vec<curios_wasm::Instr>,
        len: Vec<curios_wasm::Instr>,
        at: Vec<curios_wasm::Instr>,
    ) -> Vec<curios_wasm::Instr> {
        wasm![
            of,
            call(&self.resolve_func),
            set(&self.start),
            curios_wasm::Instr::Drop,
            set(&self.payload),
            get(&self.out),
            at,
            get(&self.payload),
            get(&self.start),
            len,
            curios_wasm::Instr::ArrayCopy {
                target_name: self.rope.payload.clone(),
                source_name: self.rope.payload.clone(),
            },
        ]
    }

    /// The byte `byte` pushes, written at `at`.
    fn byte(
        &self,
        at: Vec<curios_wasm::Instr>,
        byte: Vec<curios_wasm::Instr>,
    ) -> Vec<curios_wasm::Instr> {
        wasm![
            get(&self.out),
            at,
            byte,
            curios_wasm::Instr::ArraySet {
                type_name: self.rope.payload.clone(),
            },
        ]
    }

    /// The helper answers the leaf over what was written, `n` bytes.
    fn close(&self, n: &curios_wasm::LocalName) -> Vec<curios_wasm::Instr> {
        wasm![
            Shape::Leaf.tag(),
            get(n),
            get(&self.out),
            curios_wasm::Instr::RefAsNonNull,
            curios_wasm::Instr::StructNew {
                type_name: self.rope.leaf.clone(),
            },
            curios_wasm::Instr::Return,
        ]
    }
}

/// What a read at `i` answers of the version in `r`.
///
/// ```wat
/// v := r; p := v.payload
/// if p == null:                             ;; it handed its payload on, and is read through the newer ones
///   e := v
///   loop:
///     if e.index == i → e.element           ;; the first on the way written there holds what stood there
///     if v.reads < v.len: v.reads += 1; e := e.newer; p := e.payload; if p == null → loop
///     else: p := $list/version/payload(v)
/// p[i]
/// ```
///
/// **What it counts pays for what follows.** The steps the reads of an older version take, all together, are no more than the list is long before it takes a payload of its own, a copy as long.
fn read_version(
    rope: &RopeData,
    version: &VersionData,
    [r, i, p, v, e]: [&curios_wasm::LocalName; 5],
    get_elem: &curios_wasm::Instr,
) -> Vec<curios_wasm::Instr> {
    let reads = || version.read(v, &version.reads_field);
    let len = || version.read(v, &rope.len_field);
    let counted = || {
        let one_more = wasm![reads(), i32_const(1), curios_wasm::Instr::I32Add];
        version.write(v, &version.reads_field, one_more)
    };

    let through_newer = repeat(
        "newer",
        wasm![
            version.read(e, &version.index_field),
            get(i),
            curios_wasm::Instr::I32Eq,
            when(wasm![
                version.read(e, &version.element_field),
                curios_wasm::Instr::Return,
            ]),
            reads(),
            len(),
            curios_wasm::Instr::I32LtU,
            branch(
                wasm![
                    counted(),
                    version.read(e, &version.newer_field),
                    tee(e),
                    field_get(&version.type_name, &rope.payload_field),
                    tee(p),
                    curios_wasm::Instr::RefIsNull,
                    when(vec![br("newer")]),
                ],
                vec![
                    get(v),
                    curios_wasm::Instr::RefAsNonNull,
                    call(&version.payload_func),
                    set(p),
                ],
            ),
        ],
    );
    wasm![
        get(r),
        cast(&version.type_name),
        tee(v),
        field_get(&version.type_name, &rope.payload_field),
        tee(p),
        curios_wasm::Instr::RefIsNull,
        when(wasm![get(v), set(e), through_newer]),
        get(p),
        get(i),
        get_elem.clone(),
        curios_wasm::Instr::Return,
    ]
}

/// Run `body` once for every index `i` below the count `bound` pushes, which is re-read each turn.
fn each(
    i: &curios_wasm::LocalName,
    bound: Vec<curios_wasm::Instr>,
    body: Vec<curios_wasm::Instr>,
) -> Vec<curios_wasm::Instr> {
    let step = [get(i)]
        .into_iter()
        .chain(bound)
        .chain([curios_wasm::Instr::I32GeU, br_if("done")])
        .chain(body)
        .chain([
            get(i),
            i32_const(1),
            curios_wasm::Instr::I32Add,
            set(i),
            br("each"),
        ])
        .collect();

    vec![
        i32_const(0),
        set(i),
        block("done", vec![repeat("each", step)]),
    ]
}
