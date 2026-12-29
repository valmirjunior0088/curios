use {
    super::{
        BigEmitter, BigHelper, ClsrData, Context, EmissionClosure, EmissionData, EmissionFunction,
        EmissionFunctionName, EmissionModule, EmissionValueName, ExprEmitter, FltEmitter,
        FltHelper, ImmediateLayout, RopeData, RopeEmitter, Shape, Table, TurnEmitter, big_sub_type,
        bytes_sub_type, concrete_val, constants_data_name, elems_sub_type, floats_sub_type,
        flt_sub_type, holder_sub_type, i32_const, longs_sub_type, null, refusal_data_name,
        refusal_message, rope_base_sub_type, rope_enter_sub_type, rope_leaf_sub_type,
        rope_node_sub_type, rope_room_sub_type, rope_version_sub_type, rope_view_sub_type,
        words_sub_type,
    },
    curios_abi::{ENTRY, Namespace, PANIC, WireType},
    curios_num::Binary,
    std::{iter, mem},
};

#[derive(Debug)]
pub struct ModuleEmitter<'a, 'b> {
    table: &'a Table<'a>,
    /// The start function, as the constants emitted so far are built by it: its instructions, and the locals they name.
    start_expr: curios_wasm::Expr,
    start_locals: Vec<(curios_wasm::LocalName, curios_wasm::ValType)>,
    /// What the one data segment the constants share holds: each one's bytes, read at their offset.
    constants: Vec<u8>,
    module: &'b mut curios_wasm::Module,
}

impl<'a, 'b> ModuleEmitter<'a, 'b> {
    pub fn new(table: &'a Table<'a>, module: &'b mut curios_wasm::Module) -> Self {
        Self {
            table,
            start_expr: Default::default(),
            start_locals: Default::default(),
            constants: Default::default(),
            module,
        }
    }

    /// The room record both rope carriers' nodes reference, declared ahead of either, since a subtype may reference only an *earlier* group.
    fn emit_rope_room_type(&mut self) {
        let rope = self.table.bytes_rope();
        self.module
            .add_type(rope.room.clone(), rope_room_sub_type(&rope));
    }

    /// One rope carrier's row: its flat payload, the base, and its `leaf`/`node`/`view` subtypes and a list's `version`. Each is its own singleton recursion group — `$bytes` must canonicalize equal to the type curios-browser's bridge declares standalone, and a subtype may reference any *earlier* group or itself, as a list's `version` does.
    fn emit_rope_types(&mut self, rope: &RopeData, payload: curios_wasm::SubType) {
        self.module.add_type(rope.payload.clone(), payload);
        self.module
            .add_type(rope.base.clone(), rope_base_sub_type(rope));
        self.module
            .add_type(rope.leaf.clone(), rope_leaf_sub_type(rope));
        self.module
            .add_type(rope.node.clone(), rope_node_sub_type(rope));
        self.module
            .add_type(rope.view.clone(), rope_view_sub_type(rope));
        if let Some(version) = &rope.version {
            self.module.add_type(
                version.type_name.clone(),
                rope_version_sub_type(rope, version),
            );
        }
        self.module
            .add_type(rope.enter.clone(), rope_enter_sub_type(rope, false));
        self.module
            .add_type(rope.enter_or_null.clone(), rope_enter_sub_type(rope, true));
    }

    /// The binary rope row, over the flat `$bytes` payload — the host-boundary shape.
    fn emit_bytes_rope_types(&mut self) {
        self.emit_rope_types(&self.table.bytes_rope(), bytes_sub_type());
    }

    /// Declare a host import: a final func type plus a `(namespace, name)` import bound to `func_name`.
    fn add_host_import(
        &mut self,
        namespace: &str,
        name: &str,
        type_name: curios_wasm::TypeName,
        func_name: curios_wasm::FuncName,
        inputs: curios_wasm::ResultType,
        outputs: curios_wasm::ResultType,
    ) {
        self.module.add_type(
            type_name.clone(),
            curios_wasm::SubType {
                is_final: true,
                super_types: vec![],
                comp_type: curios_wasm::CompType::Func(curios_wasm::FuncType { inputs, outputs }),
            },
        );
        self.module.add_import(
            namespace,
            name,
            curios_wasm::Import::Func {
                func_name,
                type_name,
            },
        );
    }

    fn emit_sys_imports(&mut self) {
        // The store-described imports — exactly the functions whose call sites recorded themselves in the table, in minted-name order, a diverging row's among them. Each imports under `ffi` by the name its declaration has, so codegen neither knows who answers a row nor chooses its name.
        for function in self.table.host_funcs() {
            let signature = function.signature();
            let func_name = self.table.host_func(&function);

            self.add_host_import(
                Namespace::Ffi.as_str(),
                function.name(),
                curios_wasm::TypeName::from(func_name.as_str()),
                func_name.clone(),
                curios_wasm::ResultType::from(
                    signature
                        .imported_params()
                        .iter()
                        .map(|wire_type| self.table.wire_type(wire_type)),
                ),
                curios_wasm::ResultType::from(
                    signature
                        .imported_results()
                        .iter()
                        .map(|wire_type| self.table.wire_type(wire_type)),
                ),
            );
        }

        // Unconditional, unlike a host row's: every module has refusal sites, and a program that reaches none still declares the import a refusal would call. The parameter is the flat `$bytes` payload every `Bytes` host operand crosses as.
        self.add_host_import(
            Namespace::Sys.as_str(),
            PANIC,
            curios_wasm::TypeName::from("panic"),
            self.table.panic_func(),
            curios_wasm::ResultType::from([self.table.wire_type(&WireType::Bytes)]),
            curios_wasm::ResultType::from([]),
        );
    }

    /// The `List` mirror of [`emit_bytes_rope_types`](Self::emit_bytes_rope_types), over the flat `$elems` payload.
    fn emit_list_rope_types(&mut self) {
        self.emit_rope_types(
            &self.table.list_rope(),
            elems_sub_type(Table::top_type(true)),
        );
    }

    fn emit_flt_type(&mut self) {
        self.module.add_type(
            self.table.flt_type(),
            flt_sub_type(self.table.special_field()),
        );
    }

    /// The boxed form a `Nat` or `Int` outside the i31 takes: the `$words` magnitude array, then the `$big` struct naming it, each its own group as the rope types are.
    fn emit_big_types(&mut self) {
        let big = self.table.big();

        self.module.add_type(big.words.clone(), words_sub_type());
        self.module.add_type(
            big.big,
            big_sub_type(big.sign_field, big.limbs_field, big.words),
        );
    }

    /// The flat payload a list of `Nat` or `Int` crosses the host boundary as.
    fn emit_longs_type(&mut self) {
        self.module
            .add_type(self.table.longs_type(), longs_sub_type());
    }

    /// The flat payload a list of `Flt` crosses the host boundary as.
    fn emit_floats_type(&mut self) {
        self.module
            .add_type(self.table.floats_type(), floats_sub_type());
    }

    fn emit_cell_type(&mut self) {
        self.module.add_type(
            self.table.cell_type(),
            holder_sub_type(self.table.special_field(), Table::top_type(true)),
        );
        self.module.add_type(
            self.table.box_type(),
            holder_sub_type(self.table.special_field(), Table::top_type(true)),
        );
    }

    fn emit_tuple_types(&mut self) {
        for (arity, type_name) in self.table.tuple_types() {
            self.module.add_type(
                type_name,
                curios_wasm::SubType {
                    is_final: true,
                    super_types: vec![],
                    comp_type: curios_wasm::CompType::Struct(curios_wasm::StructType::from(
                        (0..arity).map(|index| {
                            (
                                Table::tuple_field(index),
                                curios_wasm::FieldType {
                                    storage_type: curios_wasm::StorageType::Val(Table::top_type(
                                        true,
                                    )),
                                    mutability: curios_wasm::Mutability::Const,
                                },
                            )
                        }),
                    )),
                },
            );
        }
    }

    /// One final struct per nominal row: for a family, slot zero the tag and the rest the payload slots its constructors share; for a product, the schema's row outright. Final and unrelated to every other type, so a read of one is an exact cast — the reason rows are keyed here rather than by arity — and each field is declared at the carrier [`curios_cps::Slot`] names rather than uniformly `anyref`, which is what lets a scalar payload live in a register and a list payload arrive already at its rope base.
    ///
    /// A family's tag is an `i32`, as wide as the compiler counts constructors: their arena is numbered by a `u32` and stops where it would pass one (`curios-anf`'s `Module::add_constructor`), so no tag wraps. A narrower field would save nothing, since none after it is under four bytes and each is aligned to its size, and a wider one would hold numbers no constructor has and cost a constructor of three references sixteen bytes.
    ///
    /// A slot is immutable unless some rebuild writes it ([`Table::slot_written`]), so an engine that sees every construction of a row still reads its other slots as the constants they were built with.
    fn emit_row_types(&mut self) {
        let fields: Vec<_> = self
            .table
            .row_types()
            .map(|(row, type_name, slots)| {
                let fields: Vec<_> = slots
                    .iter()
                    .enumerate()
                    .map(|(index, slot)| {
                        (
                            Table::tuple_field(index),
                            curios_wasm::FieldType {
                                storage_type: self.slot_storage_type(*slot),
                                mutability: match self.table.slot_written(row, index) {
                                    true => curios_wasm::Mutability::Var,
                                    false => curios_wasm::Mutability::Const,
                                },
                            },
                        )
                    })
                    .collect();
                (type_name, fields)
            })
            .collect();

        // A program may need no rows at all, and an empty roster must emit no group: a zero-size recursion group encodes as `0x4e` with an empty vector, which Binaryen's reader refuses.
        if fields.is_empty() {
            return;
        }

        // One recursion group for the whole roster: a row's slot may name another row, and a self-referential declaration names its own, so a forward reference is only well-formed inside a shared group.
        self.module
            .add_types(curios_wasm::RecType::from(fields.into_iter().map(
                |(type_name, fields)| {
                    (
                        type_name,
                        curios_wasm::SubType {
                            is_final: true,
                            super_types: vec![],
                            comp_type: curios_wasm::CompType::Struct(
                                curios_wasm::StructType::from(fields),
                            ),
                        },
                    )
                },
            )));
    }

    /// The wasm storage type one row slot is declared at.
    fn slot_storage_type(&self, slot: curios_cps::Slot) -> curios_wasm::StorageType {
        let reference = |type_name| {
            curios_wasm::StorageType::Val(curios_wasm::ValType::Ref(curios_wasm::RefType {
                is_nullable: true,
                heap_type: curios_wasm::HeapType::Concrete(type_name),
            }))
        };
        match slot {
            curios_cps::Slot::Tag | curios_cps::Slot::Nat => {
                curios_wasm::StorageType::Val(curios_wasm::ValType::Num(curios_wasm::NumType::I32))
            }
            curios_cps::Slot::Flt => {
                curios_wasm::StorageType::Val(curios_wasm::ValType::Num(curios_wasm::NumType::F64))
            }
            curios_cps::Slot::List => reference(self.table.list_rope().base.clone()),
            curios_cps::Slot::Closure(arity) => reference(self.table.find_envr_type(arity)),
            curios_cps::Slot::Row(row) => reference(self.table.find_row_type(row)),
            curios_cps::Slot::Opaque => curios_wasm::StorageType::Val(Table::top_type(true)),
        }
    }

    fn emit_envr_arity_types(&mut self) {
        for type_name in self.table.envr_types() {
            self.module.add_type(
                type_name,
                curios_wasm::SubType {
                    is_final: false,
                    super_types: vec![],
                    comp_type: curios_wasm::CompType::Struct(curios_wasm::StructType::from([(
                        self.table.special_field(),
                        curios_wasm::FieldType {
                            // The code field is the body's index in its arity's dispatch table, not a funcref: writing an `i32` skips the engine's per-store funcref-to-GC-heap intern at every construction.
                            storage_type: curios_wasm::StorageType::Val(curios_wasm::ValType::Num(
                                curios_wasm::NumType::I32,
                            )),
                            mutability: curios_wasm::Mutability::Const,
                        },
                    )])),
                },
            );
        }
    }

    fn emit_clsr_types(&mut self, module: &'a EmissionModule) {
        for data in module
            .clsrs()
            .iter()
            .map(|(name, _)| self.table.find_clsr(name))
        {
            self.module.add_type(
                data.envr_type(),
                curios_wasm::SubType {
                    is_final: true,
                    super_types: vec![self.table.find_envr_type(data.arity())],
                    comp_type: curios_wasm::CompType::Struct(curios_wasm::StructType::from(
                        iter::once((
                            self.table.special_field(),
                            curios_wasm::FieldType {
                                storage_type: curios_wasm::StorageType::Val(
                                    curios_wasm::ValType::Num(curios_wasm::NumType::I32),
                                ),
                                mutability: curios_wasm::Mutability::Const,
                            },
                        ))
                        // A captured value is held in its field as it is held everywhere it is read: in a register where the representation decided one, and as a reference otherwise.
                        .chain(
                            data.fields().zip(data.field_values()).map(
                                |(field_name, value_name)| {
                                    (
                                        field_name,
                                        curios_wasm::FieldType {
                                            storage_type: curios_wasm::StorageType::Val(
                                                self.table.local_type(value_name),
                                            ),
                                            mutability: curios_wasm::Mutability::Const,
                                        },
                                    )
                                },
                            ),
                        ),
                    )),
                },
            );
        }
    }

    /// One final func type per closure arity: every body of that arity is declared at it, and its arity's table is typed by it, so the `call_indirect` signature check is satisfied statically rather than at runtime. The environment is the one non-null position — a closure is always constructed — while the arguments and the result admit null, as every reference position a value crosses does: absence is null, and a padded slot's null travels through a call exactly as it travels through an edge.
    fn emit_clsr_arity_types(&mut self) {
        for (arity, type_name) in self.table.clsr_types() {
            self.module.add_type(
                type_name,
                curios_wasm::SubType {
                    is_final: true,
                    super_types: vec![],
                    comp_type: curios_wasm::CompType::Func(curios_wasm::FuncType {
                        inputs: curios_wasm::ResultType::from(
                            iter::once(Table::top_type(false))
                                .chain((0..arity).map(|_| Table::top_type(true))),
                        ),
                        outputs: curios_wasm::ResultType::from([Table::top_type(true)]),
                    }),
                },
            );
        }
    }

    fn emit_func_types(&mut self) {
        for (signature, type_name) in self.table.func_types() {
            self.module.add_type(
                type_name,
                curios_wasm::SubType {
                    is_final: true,
                    super_types: vec![],
                    // A reference position is nullable in both directions, as every reference position is: a filler a split hands across a call or a return is null, and only a read asserts otherwise. A register position holds its carrier's zero for a filler instead.
                    comp_type: curios_wasm::CompType::Func(curios_wasm::FuncType {
                        inputs: curios_wasm::ResultType::from(
                            signature
                                .params
                                .iter()
                                .map(|position| position.val_type(self.table)),
                        ),
                        outputs: curios_wasm::ResultType::from(
                            signature
                                .results
                                .iter()
                                .map(|position| position.val_type(self.table)),
                        ),
                    }),
                },
            );
        }
    }

    fn emit_let_bytes_data(&mut self, name: &'a EmissionValueName, value: &Binary) {
        // A small packed constant is its canonical immediate — a self-contained constant initializer, no data segment, no start-function code — packed by the layout every computed one is. Built as a leaf it would be the one non-canonical small value in the program, and the immediate equality would answer false against it.
        let layout = ImmediateLayout::new();
        if layout.holds(value.len()) {
            let packed = layout.pack(value.len(), value.as_bytes());
            let mut init_expr: curios_wasm::Expr = Default::default();
            init_expr.push(curios_wasm::Instr::I32Const { value: packed });
            init_expr.push(curios_wasm::Instr::RefI31);
            self.module.add_global(
                self.table.find_const(name),
                curios_wasm::Global {
                    global_type: curios_wasm::GlobalType {
                        val_type: Table::top_type(false),
                        mutability: curios_wasm::Mutability::Var,
                    },
                    expr: init_expr,
                },
            );
            return;
        }

        let bytes = value.to_bytes();
        let payload_length = i32::try_from(bytes.len()).expect("a literal's length is a word");
        let length = value.len() as i32;
        let rope = self.table.bytes_rope();
        let global_name = self.table.find_const(name);

        // The placeholder init is an empty leaf — a wasm constant expression cannot read a data segment (or call), so the real payload is built in the start function below.
        let mut init_expr: curios_wasm::Expr = Default::default();
        init_expr.push(Shape::Leaf.tag());
        init_expr.push(curios_wasm::Instr::I32Const { value: 0 });
        init_expr.push(curios_wasm::Instr::I32Const { value: 0 });
        init_expr.push(curios_wasm::Instr::ArrayNewDefault {
            type_name: rope.payload.clone(),
        });
        init_expr.push(curios_wasm::Instr::StructNew {
            type_name: rope.leaf.clone(),
        });

        self.module.add_global(
            global_name.clone(),
            curios_wasm::Global {
                global_type: curios_wasm::GlobalType {
                    val_type: curios_wasm::ValType::Ref(curios_wasm::RefType {
                        is_nullable: false,
                        heap_type: curios_wasm::HeapType::Concrete(rope.base),
                    }),
                    mutability: curios_wasm::Mutability::Var,
                },
                expr: init_expr,
            },
        );

        // A literal is a leaf: tag 0, the static length, the payload.
        self.start_expr
            .extend([Shape::Leaf.tag(), i32_const(length)]);
        let payload = Context::new_const(self.table, &mut self.start_locals, &mut self.constants)
            .constant_instrs(rope.payload, &bytes, payload_length);
        self.start_expr.extend(payload);
        self.start_expr.push(curios_wasm::Instr::StructNew {
            type_name: rope.leaf,
        });
        self.start_expr
            .push(curios_wasm::Instr::GlobalSet { global_name });
    }

    /// Emit a module-level const. Every global is declared mutable, since the start function sets those whose value no constant expression builds. An `Flt` and a small `Nat` or `Int` keep a self-contained const initializer (mutability is harmless when the init is constant); a boxed `Nat` or `Int`, `Bytes` and the aggregates declare a placeholder init and build the real value in the start function, the boxed value because its limbs come from a data segment, which no constant expression reads. `Bytes` is special-cased via [`Self::emit_let_bytes_data`] for its immediate form.
    fn emit_let_data(&mut self, name: &'a EmissionValueName, value: &'a EmissionData) {
        let constant = match value {
            EmissionData::Nat(number) => curios_cps::nat_is_small(number),
            EmissionData::Int(number) => curios_cps::int_is_small(number),
            EmissionData::Flt(_) => true,
            EmissionData::Bytes(_)
            | EmissionData::Tuple(_)
            | EmissionData::Row(..)
            | EmissionData::List(_)
            | EmissionData::Closure(_, _) => false,
        };

        match value {
            EmissionData::Bytes(value) => {
                self.emit_let_bytes_data(name, value);
            }
            EmissionData::Nat(_) | EmissionData::Int(_) | EmissionData::Flt(_) if constant => {
                let mut expr = Default::default();
                ExprEmitter::new(
                    Context::new_const(self.table, &mut self.start_locals, &mut self.constants),
                    &mut expr,
                )
                .emit_data(value);
                self.module.add_global(
                    self.table.find_const(name),
                    curios_wasm::Global {
                        global_type: curios_wasm::GlobalType {
                            val_type: Table::top_type(false),
                            mutability: curios_wasm::Mutability::Var,
                        },
                        expr,
                    },
                );
            }
            EmissionData::Nat(_)
            | EmissionData::Int(_)
            | EmissionData::Flt(_)
            | EmissionData::Tuple(_)
            | EmissionData::Row(..)
            | EmissionData::List(_)
            | EmissionData::Closure(_, _) => {
                let global_name = self.table.find_const(name);

                // A closure's global is declared at its own environment type, so every position declared at its arity's takes it with no cast; it is null until the start function builds it, a placeholder no other type admits.
                let (val_type, init_expr) = match self.table.static_type(name) {
                    Some((type_name, _)) => (
                        concrete_val(type_name.clone(), true),
                        curios_wasm::Expr::from([null(&type_name)]),
                    ),
                    None => (
                        Table::top_type(false),
                        curios_wasm::Expr::from([
                            curios_wasm::Instr::I32Const { value: 0 },
                            curios_wasm::Instr::RefI31,
                        ]),
                    ),
                };

                self.module.add_global(
                    global_name.clone(),
                    curios_wasm::Global {
                        global_type: curios_wasm::GlobalType {
                            val_type,
                            mutability: curios_wasm::Mutability::Var,
                        },
                        expr: init_expr,
                    },
                );

                ExprEmitter::new(
                    Context::new_const(self.table, &mut self.start_locals, &mut self.constants),
                    &mut self.start_expr,
                )
                .emit_data(value);
                self.start_expr
                    .push(curios_wasm::Instr::GlobalSet { global_name });
            }
        }
    }

    /// Emit the body `clsr` as the function `data` names: a closure, or a closure's heap entry.
    fn emit_let_clsr(&mut self, data: &'a ClsrData<'a>, clsr: &'a EmissionClosure) {
        let mut locals = Default::default();
        let mut expr = Default::default();

        ExprEmitter::new(Context::new_clsr(self.table, data, &mut locals), &mut expr)
            .emit_root_region(&clsr.region);

        self.module.add_func(
            data.func_name(),
            curios_wasm::Func {
                // Declared at the arity type itself, not a named subtype: the body's `ref.func` then types as `(ref $clsr/N)`, which is exactly what its arity's table holds.
                type_name: self.table.find_clsr_type(data.arity()),
                params: iter::once(self.table.special_local())
                    .chain(clsr.params.iter().map(|param| {
                        data.find_param(&param.name)
                            .unwrap_or_else(|| panic!("`ClsrData` lacks param `{}`", param.name))
                    }))
                    .collect(),
                locals,
                expr,
            },
        );
    }

    /// The entry every closure of `arity` without a twin shares in its heap table: it calls the closure natively through its own table and hands the answer to the continuation, the last parameter, in tail position.
    fn emit_heap_adapter(&mut self, arity: usize) {
        let local = |index: usize| curios_wasm::LocalName::from(format!("heap/arg/{index}"));
        let k = curios_wasm::LocalName::from("heap/k");
        let code = |envr_type: curios_wasm::TypeName| {
            [
                curios_wasm::Instr::RefCast {
                    ref_type: curios_wasm::RefType {
                        is_nullable: false,
                        heap_type: curios_wasm::HeapType::Concrete(envr_type.clone()),
                    },
                },
                curios_wasm::Instr::StructGet {
                    type_name: envr_type,
                    field_name: self.table.special_field(),
                },
            ]
        };

        let mut expr: curios_wasm::Expr = Default::default();
        // The continuation's environment first, under the answer the native call leaves.
        expr.push(curios_wasm::Instr::LocalGet {
            local_name: k.clone(),
        });
        expr.push(curios_wasm::Instr::RefAsNonNull);
        expr.push(curios_wasm::Instr::LocalGet {
            local_name: self.table.special_local(),
        });
        for index in 0..arity {
            expr.push(curios_wasm::Instr::LocalGet {
                local_name: local(index),
            });
        }
        expr.push(curios_wasm::Instr::LocalGet {
            local_name: self.table.special_local(),
        });
        for instr in code(self.table.find_envr_type(arity)) {
            expr.push(instr);
        }
        expr.push(curios_wasm::Instr::CallIndirect {
            table_name: self.table.clsr_table(arity),
            type_name: self.table.find_clsr_type(arity),
        });
        expr.push(curios_wasm::Instr::LocalGet {
            local_name: k.clone(),
        });
        for instr in code(self.table.find_envr_type(1)) {
            expr.push(instr);
        }
        expr.push(curios_wasm::Instr::ReturnCallIndirect {
            table_name: self.table.clsr_table(1),
            type_name: self.table.find_clsr_type(1),
        });

        self.module.add_func(
            self.table.heap_adapter(arity),
            curios_wasm::Func {
                type_name: self.table.find_clsr_type(arity + 1),
                params: iter::once(self.table.special_local())
                    .chain((0..arity).map(local))
                    .chain([k])
                    .collect(),
                locals: Vec::new(),
                expr,
            },
        );
    }

    /// One dispatch table per closure arity, typed `(ref null $clsr/N)` and filled by one active element segment in the module's ordered closure walk, so [`ClsrData::index`](super::ClsrData::index) is reproducible. The element type is what deletes the `call_indirect` signature check: the call site expects exactly the table's element type, so the engine proves the match statically instead of comparing type indices per dispatch. Slot 0 stays null — a shell's zeroed index field must trap, and a null entry does exactly that under `call_indirect`. A table exists for every arity the module dispatches at, because an indirect call site can survive the inlining-away of every closure definition of its arity.
    fn emit_clsr_tables(&mut self, module: &'a EmissionModule) {
        for (arity, type_name) in self.table.clsr_types() {
            let bodies = module
                .clsrs()
                .iter()
                .filter(|(_, clsr)| clsr.params.len() == arity)
                .map(|(name, _)| self.table.find_clsr(name).func_name())
                .collect();
            self.emit_dispatch_table(self.table.clsr_table(arity), type_name, bodies);
        }
    }

    /// One heap table per arity a heap call calls a closure at, laid out as that arity's closure table: each slot the heap entry of the closure in the same slot there, or the arity's adapter where the closure's function has no twin, typed at the arguments and then the continuation.
    fn emit_heap_tables(&mut self, module: &'a EmissionModule) {
        for (arity, table_name) in self.table.heap_tables() {
            let entries = module
                .clsrs()
                .iter()
                .filter(|(_, clsr)| clsr.params.len() == arity)
                .map(|(name, _)| match self.table.find_heap_clsr(name) {
                    Some(heap) => heap.func_name(),
                    None => self.table.heap_adapter(arity),
                })
                .collect();
            self.emit_dispatch_table(table_name, self.table.find_clsr_type(arity + 1), entries);
        }
    }

    /// A dispatch table typed `(ref null $type_name)` holding `bodies` from slot 1, slot 0 null, filled by one active element segment named as the table is.
    fn emit_dispatch_table(
        &mut self,
        table_name: curios_wasm::TableName,
        type_name: curios_wasm::TypeName,
        bodies: Vec<curios_wasm::FuncName>,
    ) {
        let exprs: Vec<curios_wasm::Expr> = bodies
            .into_iter()
            .map(|func_name| {
                let mut expr: curios_wasm::Expr = Default::default();
                expr.push(curios_wasm::Instr::RefFunc { func_name });
                expr
            })
            .collect();

        let slots = exprs.len() as u64 + 1;
        self.module.add_table(
            table_name.clone(),
            curios_wasm::Table {
                table_type: curios_wasm::TableType {
                    address_type: curios_wasm::AddressType::I32,
                    ref_type: curios_wasm::RefType {
                        is_nullable: true,
                        heap_type: curios_wasm::HeapType::Concrete(type_name.clone()),
                    },
                    limits: curios_wasm::Limits {
                        min: slots,
                        max: Some(slots),
                    },
                },
                expr: None,
            },
        );

        if exprs.is_empty() {
            return;
        }

        let mut offset: curios_wasm::Expr = Default::default();
        offset.push(curios_wasm::Instr::I32Const { value: 1 });

        self.module.add_elem(
            curios_wasm::ElemName::from(table_name.as_str()),
            curios_wasm::ElemSegment {
                mode: curios_wasm::ElemMode::Active { table_name, offset },
                list: curios_wasm::ElemList::Exprs(
                    curios_wasm::RefType {
                        is_nullable: false,
                        heap_type: curios_wasm::HeapType::Concrete(type_name),
                    },
                    exprs,
                ),
            },
        );
    }

    fn emit_let_func(&mut self, name: &'a EmissionFunctionName, func: &'a EmissionFunction) {
        let mut locals = Default::default();
        let mut expr = Default::default();

        ExprEmitter::new(
            Context::new_func(self.table, self.table.find_func(name), &mut locals),
            &mut expr,
        )
        .emit_root_region(&func.region);

        self.module.add_func(
            self.table.find_func(name).func_name(),
            curios_wasm::Func {
                type_name: self
                    .table
                    .find_func_type(self.table.find_func(name).signature()),
                params: func
                    .params
                    .iter()
                    .map(|param| {
                        self.table
                            .find_func(name)
                            .find_param(&param.name)
                            .unwrap_or_else(|| panic!("`FuncData` lacks param `{}`", param.name))
                    })
                    .collect(),
                locals,
                expr,
            },
        );
    }

    /// Add the refusal helpers the emitted code referenced: per class, a passive data segment holding the sentence and a function that builds the `$bytes` payload from it, hands that to `sys.panic` and ends in the `unreachable` the import's return would otherwise need. The payload is built where the refusal fires, a path taken at most once, so a module pays nothing at start-up for a message it never prints.
    fn emit_refuse_funcs(&mut self) {
        for (class, func_name) in self.table.refuse_funcs() {
            let bytes =
                refusal_message(class, |member| self.table.member(member).to_owned()).into_bytes();
            let length = bytes.len() as i32;
            let data_name = refusal_data_name(class);
            let type_name = curios_wasm::TypeName::from(func_name.as_str());

            self.module.add_data(
                data_name.clone(),
                curios_wasm::DataSegment {
                    mode: curios_wasm::DataMode::Passive,
                    bytes,
                },
            );

            self.module.add_type(
                type_name.clone(),
                curios_wasm::SubType {
                    is_final: true,
                    super_types: vec![],
                    comp_type: curios_wasm::CompType::Func(curios_wasm::FuncType {
                        inputs: curios_wasm::ResultType::from([]),
                        outputs: curios_wasm::ResultType::from([]),
                    }),
                },
            );

            let mut expr: curios_wasm::Expr = Default::default();
            expr.push(curios_wasm::Instr::I32Const { value: 0 });
            expr.push(curios_wasm::Instr::I32Const { value: length });
            expr.push(curios_wasm::Instr::ArrayNewData {
                type_name: self.table.bytes_rope().payload,
                data_name,
            });
            expr.push(curios_wasm::Instr::Call {
                func_name: self.table.panic_func(),
            });
            expr.push(curios_wasm::Instr::Unreachable);

            self.module.add_func(
                func_name,
                curios_wasm::Func {
                    type_name,
                    params: vec![],
                    locals: vec![],
                    expr,
                },
            );
        }
    }

    /// Add `$list/empty` where the emitted code reached it: an immutable empty leaf, built by a constant expression since it reads nothing.
    fn emit_list_empty(&mut self) {
        if !self.table.list_empty_used() {
            return;
        }

        let rope = self.table.list_rope();
        let mut expr: curios_wasm::Expr = Default::default();
        expr.push(Shape::Leaf.tag());
        expr.push(curios_wasm::Instr::I32Const { value: 0 });
        expr.push(curios_wasm::Instr::ArrayNewFixed {
            type_name: rope.payload,
            length: 0,
        });
        expr.push(curios_wasm::Instr::StructNew {
            type_name: rope.leaf,
        });

        self.module.add_global(
            self.table.list_empty_global(),
            curios_wasm::Global {
                global_type: curios_wasm::GlobalType {
                    val_type: curios_wasm::ValType::Ref(curios_wasm::RefType {
                        is_nullable: false,
                        heap_type: curios_wasm::HeapType::Concrete(rope.base),
                    }),
                    mutability: curios_wasm::Mutability::Const,
                },
                expr,
            },
        );
    }

    /// Add `$frames/used` where the emitted code guards a call: a mutable word starting at zero, the frame budget's spent weight.
    fn emit_frames_used(&mut self) {
        if !self.table.frames_used_reached() {
            return;
        }

        let mut expr: curios_wasm::Expr = Default::default();
        expr.push(curios_wasm::Instr::I32Const { value: 0 });
        self.module.add_global(
            self.table.frames_used_global(),
            curios_wasm::Global {
                global_type: curios_wasm::GlobalType {
                    val_type: curios_wasm::ValType::Num(curios_wasm::NumType::I32),
                    mutability: curios_wasm::Mutability::Var,
                },
                expr,
            },
        );
    }

    /// Add the rope helpers the emitted code referenced. Helpers whose bodies call other helpers go first: *building* a body references its callees through the table, so the callee used-flags must settle before they are read — deep host-boundary forms, then what calls `force` or nothing (`norm`, `box`, `eql`, the pointwise three, `replicate`, `map`, `slice`, `read`, `resolve`), then `exact`, then `overwrite` and the `set` it falls back to, then `force`/`embed`.
    fn emit_rope_funcs(&mut self) {
        let mut ropes = RopeEmitter::new(self.table, self.module);

        // First, since each calls the list's own force or embed, which the checks below then find marked.
        for leaf in self.table.scalars_forces() {
            ropes.emit_scalars_force_func(leaf, self.table.scalars_force_func(leaf));
        }

        for leaf in self.table.scalars_embeds() {
            ropes.emit_scalars_embed_func(leaf, self.table.scalars_embed_func(leaf));
        }

        if self.table.list_bytes_force_used() {
            ropes.emit_list_bytes_force_func(self.table.list_bytes_force_func());
        }

        if self.table.list_bytes_embed_used() {
            ropes.emit_list_bytes_embed_func(self.table.list_bytes_embed_func());
        }

        if self.table.bytes_push_used() {
            ropes.emit_push_func(
                self.table.bytes_push_func(),
                self.table.bytes_resolve_func(),
            );
        }

        if self.table.bytes_join_used() {
            ropes.emit_join_func(
                self.table.bytes_join_func(),
                self.table.bytes_box_func(),
                self.table.bytes_resolve_func(),
            );
        }

        if self.table.bytes_norm_used() {
            ropes.emit_norm_func(self.table.bytes_norm_func(), self.table.bytes_force_func());
        }

        if self.table.bytes_box_used() {
            ropes.emit_box_func(self.table.bytes_box_func());
        }

        if self.table.bytes_eql_used() {
            ropes.emit_eql_func(
                &self.table.bytes_rope(),
                self.table.bytes_eql_func(),
                self.table.bytes_force_func(),
            );
        }

        if self.table.bytes_replicate_used() {
            ropes.emit_replicate_func(self.table.bytes_replicate_func());
        }

        if self.table.list_map_used() {
            ropes.emit_map_func(self.table.list_map_func(), self.table.list_force_func());
        }

        if self.table.bytes_slice_used() {
            ropes.emit_slice_func(
                &self.table.bytes_rope(),
                self.table.bytes_slice_func(),
                self.table.bytes_force_func(),
            );
        }

        if self.table.list_slice_used() {
            ropes.emit_slice_func(
                &self.table.list_rope(),
                self.table.list_slice_func(),
                self.table.list_force_func(),
            );
        }

        if self.table.bytes_read_used() {
            ropes.emit_read_func(
                &self.table.bytes_rope(),
                self.table.bytes_read_func(),
                self.table.bytes_force_func(),
            );
        }

        if self.table.list_read_used() {
            ropes.emit_read_func(
                &self.table.list_rope(),
                self.table.list_read_func(),
                self.table.list_force_func(),
            );
        }

        if self.table.bytes_resolve_used() {
            ropes.emit_resolve_func(&self.table.bytes_rope(), self.table.bytes_resolve_func());
        }

        if self.table.list_resolve_used() {
            ropes.emit_resolve_func(&self.table.list_rope(), self.table.list_resolve_func());
        }

        // After everything that takes a run exact — a host operand, a settle, a host list's elements — and before `force`, which it calls.
        if self.table.bytes_exact_used() {
            ropes.emit_exact_func(
                &self.table.bytes_rope(),
                self.table.bytes_exact_func(),
                self.table.bytes_force_func(),
            );
        }

        if self.table.list_exact_used() {
            ropes.emit_exact_func(
                &self.table.list_rope(),
                self.table.list_exact_func(),
                self.table.list_force_func(),
            );
        }

        // Before `set`, which it falls back to.
        if self.table.list_overwrite_used() {
            ropes.emit_overwrite_func(
                &self.table.list_rope(),
                self.table.list_overwrite_func(),
                self.table.list_set_func(),
            );
        }

        if self.table.list_set_used() {
            ropes.emit_set_func(
                &self.table.list_rope(),
                &Table::list_version(),
                self.table.list_set_func(),
                self.table.list_force_func(),
            );
        }

        if self.table.bytes_force_used() {
            ropes.emit_force_func(
                &self.table.bytes_rope(),
                self.table.bytes_force_func(),
                Table::bytes_write_func(),
            );
        }

        // `set`, `read` and `force` alone ask for a version's payload, and each of the first two calls the last.
        if self.table.list_force_used() {
            ropes.emit_version_payload_func(&self.table.list_rope(), &Table::list_version());
            ropes.emit_force_func(
                &self.table.list_rope(),
                self.table.list_force_func(),
                Table::list_write_func(),
            );
        }

        if self.table.bytes_embed_used() {
            ropes.emit_embed_func(&self.table.bytes_rope(), self.table.bytes_embed_func());
        }

        if self.table.list_embed_used() {
            ropes.emit_embed_func(&self.table.list_rope(), self.table.list_embed_func());
        }
    }

    /// Add the big-number helpers the emitted code referenced, in [`BigHelper::ALL`]'s order. The used flag is read as each helper is reached rather than up front, because a body built earlier in the walk marks the helpers it calls.
    fn emit_big_funcs(&mut self) {
        let mut bigs = BigEmitter::new(self.table, self.module);

        for helper in BigHelper::ALL {
            if self.table.big_used(helper) {
                bigs.emit_func(helper);
            }
        }
    }

    /// Add the float helpers the emitted code referenced, in [`FltHelper::ALL`]'s order.
    fn emit_flt_funcs(&mut self) {
        let mut flts = FltEmitter::new(self.module);

        for helper in FltHelper::ALL {
            if self.table.flt_used(helper) {
                flts.emit_func(helper);
            }
        }
    }

    pub fn emit_module(&mut self, module: &'a EmissionModule) {
        self.emit_flt_type();
        self.emit_big_types();
        self.emit_longs_type();
        self.emit_floats_type();
        self.emit_rope_room_type();
        self.emit_bytes_rope_types();
        self.emit_list_rope_types();
        self.emit_cell_type();
        self.emit_tuple_types();
        self.emit_clsr_arity_types();
        self.emit_envr_arity_types();
        self.emit_row_types();
        self.emit_clsr_types(module);
        self.emit_func_types();

        for (name, value) in module.consts() {
            self.emit_let_data(name, value);
        }

        for (name, clsr) in module.clsrs() {
            self.emit_let_clsr(self.table.find_clsr(name), clsr);
        }

        self.emit_clsr_tables(module);

        // A heap entry is emitted only at an arity some heap call dispatches at, since only a heap table reaches it.
        for (name, heap) in module.heap_clsrs() {
            if self
                .table
                .heap_tables()
                .any(|(arity, _)| arity + 1 == heap.params.len())
            {
                let data = self
                    .table
                    .find_heap_clsr(name)
                    .unwrap_or_else(|| panic!("`Table` lacks the heap entry of `{name}`"));
                self.emit_let_clsr(data, heap);
            }
        }
        for (arity, _) in self.table.heap_tables().collect::<Vec<_>>() {
            self.emit_heap_adapter(arity);
        }
        self.emit_heap_tables(module);

        for (name, func) in module.funcs() {
            self.emit_let_func(name, func);
        }

        // The entrypoint is what the host invokes, under the wire name `curios-abi` states rather than under whatever the naming scheme spelled the function. A program that can suspend exports its turns instead, the advance beside the entry; every other function, closure, and const is reached only internally.
        if let Some(name) = module.entry() {
            let func_name = self.table.find_func(name).func_name();
            match module.entry_suspension() {
                None => self
                    .module
                    .add_export(ENTRY, curios_wasm::Export::Func(func_name)),
                Some(row) => {
                    TurnEmitter::new(self.table, self.module).emit_turns(func_name, row);
                }
            }
        }

        self.emit_rope_funcs();
        self.emit_list_empty();
        self.emit_frames_used();
        self.emit_big_funcs();
        self.emit_flt_funcs();
        // After the rope and big-number helpers, whose bodies refuse too: only now is the set of reached classes complete.
        self.emit_refuse_funcs();
        self.emit_sys_imports();

        if !self.constants.is_empty() {
            self.module.add_data(
                constants_data_name(),
                curios_wasm::DataSegment {
                    mode: curios_wasm::DataMode::Passive,
                    bytes: mem::take(&mut self.constants),
                },
            );
        }

        let start_type_name = curios_wasm::TypeName::from("start");

        self.module.add_type(
            start_type_name.clone(),
            curios_wasm::SubType {
                is_final: true,
                super_types: vec![],
                comp_type: curios_wasm::CompType::Func(curios_wasm::FuncType {
                    inputs: curios_wasm::ResultType::from([]),
                    outputs: curios_wasm::ResultType::from([]),
                }),
            },
        );

        let start_func_name = curios_wasm::FuncName::from("start");

        self.module.add_func(
            start_func_name.clone(),
            curios_wasm::Func {
                type_name: start_type_name,
                params: vec![],
                locals: mem::take(&mut self.start_locals),
                expr: mem::take(&mut self.start_expr),
            },
        );

        self.module.set_start(start_func_name);
    }
}
