//! The limits the engines that run a module state, each once, and the count that holds a module to them.
//!
//! WebAssembly's validity bounds no count of what a module declares, and each engine refuses a module past limits of its own. They are stated by the JavaScript interface (its section on implementation limits), by V8 (`wasm-limits.h`), SpiderMonkey (`WasmConstants.h`) and JavaScriptCore (`WasmLimits.h`), and by Wasmtime, whose validator states its own (`wasmparser`'s `limits.rs`) and whose store states how many tables it takes (`DEFAULT_TABLE_LIMIT`). They differ in both directions, so a module one of them takes another may refuse.
//!
//! **Each limit is the smallest figure any of them states**, and every module is held to it, whatever engine it is bound for: one module runs on them all, and nothing asks which one will.
//!
//! **A module past one is refused by name**, and the refusal is the program's ([`Exceeded::report`]): what a program makes long or wide is emitted in a form that stays inside, and what has no such form is counted.
//!
//! SpiderMonkey also refuses a function whose native frame passes 512 KiB. The frame is its own compilers' layout, which no count here answers for, so it is not held.

#[cfg(test)]
mod tests;

use {
    super::{CompType, ElemList, ElemMode, Expr, Import, Instr, Module, TypeName},
    curios_common::{About, Report, Said},
    std::{collections::HashMap, fmt},
};

/// The most a module holds of each thing an engine counts.
#[derive(Debug, Clone, Copy)]
pub struct Envelope {
    /// Fields of a struct type.
    pub fields: usize,
    /// Elements of an array one `array.new_fixed` makes.
    pub fixed_elements: usize,
    /// Parameters of a function type.
    pub params: usize,
    /// Results of a function type.
    pub results: usize,
    /// Locals of a function, its parameters among them.
    pub locals: usize,
    /// Bytes of a function's entry of the code section, without the size it is written after.
    pub code: usize,
    /// Entries of a `br_table`, its default apart.
    pub branches: usize,
    /// Tables, the imported ones among them.
    pub tables: usize,
    /// Memories, the imported ones among them.
    pub memories: usize,
    /// Data segments.
    pub datas: usize,
    /// Element segments.
    pub elems: usize,
    /// Slots a table starts with, and entries of an element segment.
    pub slots: usize,
    /// Bytes of each name an import is resolved by, and of an export's.
    pub name: usize,
    /// Types, functions, globals, imports and exports, of each.
    pub items: usize,
    /// Types a type stands under, one above another.
    pub supertypes: usize,
    /// Bytes of the module.
    pub module: usize,
}

impl Envelope {
    /// The smallest figure any engine states for each.
    pub const ENGINES: Self = Self {
        fields: 10_000,
        fixed_elements: 10_000,
        params: 1_000,
        results: 1_000,
        locals: 50_000,
        code: 7_654_321,
        branches: 65_520,
        tables: 10_000,
        memories: 100,
        datas: 100_000,
        elems: 100_000,
        slots: 10_000_000,
        name: 100_000,
        items: 1_000_000,
        supertypes: 63,
        module: 1 << 30,
    };

    /// Refuse `module` at the first limit it passes, of those its items and instructions are counted against. What its bytes are counted against, [`code`](Self::code) and [`module`](Self::module), the encoder asks of what it wrote.
    pub(crate) fn hold(&self, module: &Module) -> Result<(), Exceeded> {
        self.hold_types(module)?;
        self.hold_items(module)?;

        for (name, func) in module.funcs() {
            let owner = format!("the function `{name}`");
            let locals = func.params.len() + func.locals.len();
            within(locals, self.locals, || (owner.clone(), "locals"))?;
            self.hold_expr(&owner, &func.expr)?;
        }
        for (name, global) in module.globals() {
            self.hold_expr(&format!("the global `{name}`"), &global.expr)?;
        }
        for (name, table) in module.tables() {
            let owner = format!("the table `{name}`");
            let slots = usize::try_from(table.table_type.limits.min)
                .expect("a table's slots are counted in a word");
            within(slots, self.slots, || (owner.clone(), "slots"))?;
            if let Some(expr) = &table.expr {
                self.hold_expr(&owner, expr)?;
            }
        }
        for (name, elem) in module.elems() {
            let owner = format!("the element segment `{name}`");
            if let ElemMode::Active { offset, .. } = &elem.mode {
                self.hold_expr(&owner, offset)?;
            }
            let entries = match &elem.list {
                ElemList::Funcs(funcs) => funcs.len(),
                ElemList::Exprs(_, exprs) => {
                    for expr in exprs {
                        self.hold_expr(&owner, expr)?;
                    }
                    exprs.len()
                }
            };
            within(entries, self.slots, || (owner, "entries"))?;
        }

        Ok(())
    }

    fn hold_types(&self, module: &Module) -> Result<(), Exceeded> {
        let mut depths: HashMap<&TypeName, usize> = HashMap::new();
        for (name, sub_type) in module.types().iter().flat_map(|group| &group.sub_types) {
            let owner = || format!("the type `{name}`");
            match &sub_type.comp_type {
                CompType::Struct(struct_type) => {
                    let fields = struct_type.fields.len();
                    within(fields, self.fields, || (owner(), "fields"))?;
                }
                CompType::Func(func_type) => {
                    let (params, results) = (func_type.inputs().len(), func_type.outputs().len());
                    within(params, self.params, || (owner(), "parameters"))?;
                    within(results, self.results, || (owner(), "results"))?;
                }
                CompType::Array(_) => {}
            }

            let above = sub_type.super_types.iter().map(|above| {
                depths.get(above).unwrap_or_else(|| {
                    panic!("the type `{name}` extends `{above}`, which is not declared before it")
                }) + 1
            });
            // A type that extends none stands under none.
            let depth = above.max().unwrap_or(0);
            within(depth, self.supertypes, || {
                (owner(), "supertypes one above another")
            })?;
            depths.insert(name, depth);
        }

        within(depths.len(), self.items, || (the_module(), "types"))
    }

    fn hold_items(&self, module: &Module) -> Result<(), Exceeded> {
        let imports = module.imports();
        let imported =
            |of: fn(&Import) -> bool| imports.iter().filter(|(_, _, import)| of(import)).count();
        let funcs = imported(|import| import.func_name().is_some()) + module.funcs().len();
        let globals = imported(|import| import.global_name().is_some()) + module.globals().len();
        let tables = imported(|import| import.table_name().is_some()) + module.tables().len();
        let memories = imported(|import| import.mem_name().is_some()) + module.mems().len();

        for (count, limit, counted) in [
            (imports.len(), self.items, "imports"),
            (funcs, self.items, "functions"),
            (globals, self.items, "globals"),
            (module.exports().len(), self.items, "exports"),
            (tables, self.tables, "tables"),
            (memories, self.memories, "memories"),
            (module.datas().len(), self.datas, "data segments"),
            (module.elems().len(), self.elems, "element segments"),
        ] {
            within(count, limit, || (the_module(), counted))?;
        }

        // A name past its limit is too long to show.
        let resolved = imports.iter().flat_map(|(module, name, _)| [module, name]);
        for name in resolved {
            within(name.len(), self.name, || {
                ("an import's name".to_string(), "bytes")
            })?;
        }
        for (name, _) in module.exports() {
            within(name.len(), self.name, || {
                ("an export's name".to_string(), "bytes")
            })?;
        }

        Ok(())
    }

    /// The instructions of `expr`, which `owner` holds, those of every block in it among them.
    fn hold_expr(&self, owner: &str, expr: &Expr) -> Result<(), Exceeded> {
        let mut pending = vec![expr.instrs.as_slice()];
        while let Some(instrs) = pending.pop() {
            for instr in instrs {
                match instr {
                    Instr::Block { instructions, .. } | Instr::Loop { instructions, .. } => {
                        pending.push(instructions);
                    }
                    Instr::If {
                        then_instructions,
                        else_instructions,
                        ..
                    } => pending.extend([then_instructions.as_slice(), else_instructions]),
                    Instr::ArrayNewFixed { length, .. } => {
                        let elements =
                            usize::try_from(*length).expect("a word holds an array's length");
                        within(elements, self.fixed_elements, || {
                            (format!("a fixed array in {owner}"), "elements")
                        })?;
                    }
                    Instr::BrTable { label_names, .. } => {
                        within(label_names.len(), self.branches, || {
                            (format!("a jump table in {owner}"), "entries")
                        })?;
                    }
                    // No engine counts anything of the others.
                    _ => {}
                }
            }
        }

        Ok(())
    }
}

/// What holds a thing a module is counted against as a whole.
pub fn the_module() -> String {
    "the module".to_string()
}

/// Refuse `count` past `limit`, `said` telling what has that many and of what.
pub fn within(
    count: usize,
    limit: usize,
    said: impl FnOnce() -> (String, &'static str),
) -> Result<(), Exceeded> {
    if count <= limit {
        return Ok(());
    }
    let (holder, counted) = said();

    Err(Exceeded {
        holder,
        count,
        counted,
        limit,
    })
}

/// A limit a module passes: what holds too many of what, how many, and the most the engines take.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Exceeded {
    holder: String,
    count: usize,
    counted: &'static str,
    limit: usize,
}

impl fmt::Display for Exceeded {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self {
            holder,
            count,
            counted,
            limit,
        } = self;

        write!(
            formatter,
            "{holder} has {count} {counted}, and an engine takes at most {limit}"
        )
    }
}

impl Exceeded {
    /// The refusal as it is shown, about the program it was building: a program large enough reaches a limit of the engines, so it is the program's refusal and no defect of the compiler's.
    pub fn report(&self) -> Box<Report> {
        let mut said = Said::line("engine limit");
        said.stating("the emitted module passes a limit of the engines that run it");
        said.stating(self);

        Box::new(Report::about(About::Named("the program".to_string()), said))
    }
}
