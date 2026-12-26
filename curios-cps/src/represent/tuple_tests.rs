//! Which widths of tuple reach a value a read takes apart, so the emitter tests for those alone: each construction an edge hands it, and none known where something the module does not see does.

use {
    super::{test_support::*, *},
    crate::*,
};

/// The widths known to reach a join that reads its parameter's first field, in a module that builds a tuple of two and one of three: entered on one arm of a switch with the first of `handed` and on the other with the second, each the tuple of that width, or what the host passes.
fn widths_reaching(handed: [Option<usize>; 2]) -> Option<BTreeSet<usize>> {
    let mut module = Module::new();
    let flag = module.add_value(Some("flag".into()));
    let outside = module.add_value(Some("outside".into()));
    let built = [2, 3].map(|width| (width, module.add_value(None)));
    let joined = module.add_value(Some("joined".into()));
    let field = module.add_value(Some("field".into()));
    let join = module.reserve_continuation();
    let done = finish(&mut module, vec![Atom::Value(field)]);
    let read = module.add_node(Node::LetIntrinsic {
        result: field,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(joined)],
        next: done,
    });
    resume(&mut module, join, vec![joined], read);
    let [first, second] = handed.map(|handed| {
        let value = match handed {
            Some(width) => {
                built
                    .iter()
                    .find(|(built, _)| *built == width)
                    .expect("a width the module builds")
                    .1
            }
            None => outside,
        };
        Edge {
            target: join,
            args: vec![Atom::Value(value)],
        }
    });
    let mut body = module.add_node(Node::Switch {
        scrutinee: Atom::Value(flag),
        cases: [(0, first)].into(),
        default: Some(second),
    });
    for (width, value) in built {
        body = module.add_node(Node::LetValue {
            result: value,
            value: ValueExpr::Tuple(vec![nat(0); width]),
            next: body,
        });
    }
    entry(&mut module, vec![flag, outside], body);

    representation(&module).tuples.get(&joined).cloned()
}

#[test]
fn a_tuple_read_knows_every_width_that_reaches_it_and_no_other() {
    assert_eq!(
        widths_reaching([Some(2), Some(2)]),
        Some(BTreeSet::from([2]))
    );
    assert_eq!(
        widths_reaching([Some(2), Some(3)]),
        Some(BTreeSet::from([2, 3]))
    );
}

/// What the host passes may be a tuple of any width, whatever stands beside it on another edge.
#[test]
fn a_tuple_read_something_unseen_reaches_knows_no_width() {
    assert_eq!(widths_reaching([Some(2), None]), None);
}
