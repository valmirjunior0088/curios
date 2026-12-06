//! The driver's introspection surface: one borrowed view per intermediate representation, and the rungs `wonder --stage` asks for by name, a declaration's part read off the rungs that hold one.

use {
    crate::CompileError,
    curios_common::SyntaxRegistry,
    curios_module::SYNTAX,
    curios_surface::{Entrypoint, FormScope, Lowered, Spellable, Spelling},
    curios_unit::Predecessors,
    std::{fmt, rc::Rc},
};

/// A borrowed view of one intermediate representation, handed to the caller's `observe` callback the moment that stage is produced. This is the pipeline's only introspection surface — `wonder --stage`'s dumps and the test suites' IR assertions both hang off it — and borrowing keeps the driver from retaining any stage it has already lowered past.
///
/// The rungs end at the emitted module, the last representation the compiler controls: what Binaryen makes of it is the browser target's `.wasm`, inspected there by hand.
pub enum Stage<'a> {
    Text(&'a Entrypoint),
    /// The lowered module, as `curios_module::into_core` produced it: syntax that nothing has checked. Its terms are the lowered ones ([`Lowered`]), which hold Core's forms beside the lowering's own — a name as written, an operator, a literal, a match's matrix, a hole, a written sort — and the entries its items hold are unelaborated. Useful for debugging the lowering; not a typed program.
    Core(&'a curios_core::Program<Lowered>, DumpScope<'a>),
    /// Core after elaboration and zonking, which is the program every later stage consumes. Metavariable-free by construction — each item is zonked strictly where it is published, which errors on an unsolved hole — with universes validated, positivity checked, totality recorded, and both erasure obligations gated. It carries the entry's own items only; the prelude is scope every later stage is seeded from, not a run of items in front of them.
    ///
    /// Where [`Stage::Core`] holds the lowered term, this holds Core's own, which has no form of the lowering's and no metavariable left: this is the stage `curios_cert::certify_definitions` takes, and [`Stage::Core`] is no input of its type.
    CoreElab(&'a curios_core::Program, DumpScope<'a>),
    Anf(&'a curios_anf::Module),
    AnfOptm(&'a curios_anf::Module),
    Cps(&'a curios_cps::Module),
    CpsOptm(&'a curios_cps::Module),
    /// The emitted module, beside the optimized CPS module it was emitted from, whose lineages name what each declaration emitted.
    Wasm {
        module: &'a curios_wasm::Module,
        from: &'a curios_cps::Module,
    },
}

/// A rung of the pipeline: what each stage is, as `wonder --stage` asks for it by name, either one a unit has or one a declaration's part is read off.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rung {
    Unit(UnitRung),
    Part(PartRung),
}

/// A rung a unit has: its text, its lowered module and its elaborated one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnitRung {
    Text,
    Core,
    CoreElab,
}

/// A rung past a unit's, which a declaration's part is read off: from `anf` to `wasm`, what each holds of the declaration's lineage.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PartRung {
    Anf,
    AnfOptm,
    Cps,
    CpsOptm,
    Wasm,
}

impl Rung {
    /// Every rung, in the order the driver emits them.
    pub const ALL: [Rung; 8] = [
        Rung::Unit(UnitRung::Text),
        Rung::Unit(UnitRung::Core),
        Rung::Unit(UnitRung::CoreElab),
        Rung::Part(PartRung::Anf),
        Rung::Part(PartRung::AnfOptm),
        Rung::Part(PartRung::Cps),
        Rung::Part(PartRung::CpsOptm),
        Rung::Part(PartRung::Wasm),
    ];

    /// The name a reader asks for the rung by.
    pub fn name(self) -> &'static str {
        match self {
            Rung::Unit(UnitRung::Text) => "text",
            Rung::Unit(UnitRung::Core) => "core",
            Rung::Unit(UnitRung::CoreElab) => "core-elab",
            Rung::Part(PartRung::Anf) => "anf",
            Rung::Part(PartRung::AnfOptm) => "anf-optm",
            Rung::Part(PartRung::Cps) => "cps",
            Rung::Part(PartRung::CpsOptm) => "cps-optm",
            Rung::Part(PartRung::Wasm) => "wasm",
        }
    }

    /// The rung named `name`, where one is.
    pub fn named(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|rung| rung.name() == name)
    }
}

impl UnitRung {
    /// Whether a program read from Curios/Core has the rung: its elaborated module, the two before it being a lowering's, which Curios/Core has none of.
    pub fn of_core_text(self) -> bool {
        self == UnitRung::CoreElab
    }
}

/// What a compile asked for one rung answers of it.
pub enum Reached<T> {
    /// The rung was made: what was read of it, beside how the compile went on past it, which a failure past the rung does not unmake.
    Made {
        read: T,
        then: Result<(), CompileError>,
    },
    /// The compile stopped before it made the rung.
    Unmade(CompileError),
}

impl<T> Reached<T> {
    /// What was read of the rung where the driver emitted it, if it did, beside how the compile ended.
    ///
    /// **The one statement that a compile which ended made every rung**: the driver emits each on its way to the emitted module, so a compile that ended passed the one asked.
    pub(crate) fn of(made: Option<T>, then: Result<(), CompileError>) -> Self {
        match (made, then) {
            (Some(read), then) => Reached::Made { read, then },
            (None, Err(error)) => Reached::Unmade(error),
            (None, Ok(())) => unreachable!("a compile that ends has emitted every rung"),
        }
    }
}

/// What a part rung holds, as a declaration's part is read off it: an ANF module, a CPS module, or the emitted module with the CPS module it was emitted from.
pub enum PartView<'a> {
    Anf(&'a curios_anf::Module),
    Cps(&'a curios_cps::Module),
    Wasm {
        module: &'a curios_wasm::Module,
        from: &'a curios_cps::Module,
    },
}

/// What a dump of Core is written over: the registry the program was compiled with and the units before it, whose entries a test's and a foreign row's forms are made against ([`FormScope`]).
#[derive(Clone, Copy)]
pub struct DumpScope<'a> {
    pub syntax: &'a SyntaxRegistry,
    pub predecessors: Predecessors<'a>,
}

impl DumpScope<'_> {
    /// What a dump of Core is written under: Curios/Core proper, as a text of its own, a test's and a foreign row's forms made against the units before it.
    pub fn spelling(&self) -> Spelling {
        let units = self.predecessors.placed();
        let scope = FormScope::over(
            *self.syntax,
            units.iter().map(|(definitions, ..)| *definitions),
        );

        Spelling::core_text(self.syntax)
            .with_form_scope(Rc::new(scope))
            .written_as_text()
    }
}

impl<'a> Stage<'a> {
    /// The rung this stage is.
    pub fn rung(&self) -> Rung {
        match self {
            Stage::Text(_) => Rung::Unit(UnitRung::Text),
            Stage::Core(..) => Rung::Unit(UnitRung::Core),
            Stage::CoreElab(..) => Rung::Unit(UnitRung::CoreElab),
            Stage::Anf(_) => Rung::Part(PartRung::Anf),
            Stage::AnfOptm(_) => Rung::Part(PartRung::AnfOptm),
            Stage::Cps(_) => Rung::Part(PartRung::Cps),
            Stage::CpsOptm(_) => Rung::Part(PartRung::CpsOptm),
            Stage::Wasm { .. } => Rung::Part(PartRung::Wasm),
        }
    }

    /// What this stage holds as a declaration's part is read off it, where it is a part rung.
    pub fn part(&self) -> Option<PartView<'a>> {
        match *self {
            Stage::Text(_) | Stage::Core(..) | Stage::CoreElab(..) => None,
            Stage::Anf(module) | Stage::AnfOptm(module) => Some(PartView::Anf(module)),
            Stage::Cps(module) | Stage::CpsOptm(module) => Some(PartView::Cps(module)),
            Stage::Wasm { module, from } => Some(PartView::Wasm { module, from }),
        }
    }
}

impl fmt::Display for Stage<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Stage::Text(entrypoint) => write!(f, "{}", entrypoint.printed(&SYNTAX)),
            Stage::Core(program, scope) => {
                write!(f, "{}", program.spelled(&Rc::new(scope.spelling())))
            }
            Stage::CoreElab(program, scope) => {
                write!(f, "{}", program.spelled(&Rc::new(scope.spelling())))
            }
            Stage::Anf(module) => write!(f, "{module}"),
            Stage::AnfOptm(module) => write!(f, "{module}"),
            Stage::Cps(module) => write!(f, "{module}"),
            Stage::CpsOptm(module) => write!(f, "{module}"),
            // The one stage dump rendered within a width: `wonder --stage wasm` is a manual-inspection surface, and wide signature lines break one binding per line there. The other document-based dumps use the unbounded layout, their printers having no break points worth fitting.
            Stage::Wasm { module, .. } => write!(f, "{}", module.display_within(100)),
        }
    }
}
