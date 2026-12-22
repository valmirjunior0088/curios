//! What the suites share: the modules they explicate and the readings of what comes out.

use {crate::*, curios_num::Natural};

pub fn nat(builder: &mut curios_anf::Builder, value: u32) -> curios_anf::Atom {
    let constant = builder.constant(curios_anf::Constant::Nat(Natural::from(value)));
    curios_anf::Atom::Constant(constant)
}

/// Every completed explication has already passed `curios_cps::Module::verify_unsettled` inside `explicate_module`; the shape assertions on top ask the graph.
///
/// They ask the graph rather than the printed text: a spelling belongs to the printer, so an assertion over it is a claim about how a Rust variant is rendered, which a printer change can turn quietly vacuous rather than failing. The printed module is still what a failure reports, because that is what a reader needs in front of them.
pub fn explicated(module: &curios_anf::Module) -> curios_cps::Module {
    explicate_module(module)
}

pub fn has_node(
    module: &curios_cps::Module,
    predicate: impl Fn(&curios_cps::Node) -> bool,
) -> bool {
    module.nodes().iter().flatten().any(predicate)
}
