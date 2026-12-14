//! The marking walk: which binders it asks, what it stands in for the binders around them, and that a term it changes nothing in comes back the node it was; and the carrying walk, which hands a term its twin's marks and keeps its own names.

use {super::*, crate::*, curios_common::Plicity, std::collections::BTreeMap};

/// A checker that answers yes of a sort and of a variable it entered at `Prop`, and keeps a record of what it was asked: a rule chosen to tell the walk's questions apart, and not the one a checker asks.
#[derive(Default)]
struct Sorts {
    minted: u64,
    entered: Vec<(Free, Option<Term>)>,
    asked: Vec<Term>,
}

impl ProofBinders for Sorts {
    type Refusal = ();

    fn proves(&mut self, type_: &Term) -> Result<bool, ()> {
        self.asked.push(type_.clone());
        let propositions = self
            .entered
            .iter()
            .filter(|(_, type_)| {
                type_.as_ref().is_some_and(|type_| {
                    matches!(
                        &**type_,
                        Subterm::Sort(Sort {
                            quality: Quality::Prop,
                            level: _
                        })
                    )
                })
            })
            .map(|(binder, _)| (*binder, ()))
            .collect::<BTreeMap<_, _>>();

        Ok(match &**type_ {
            Subterm::Sort(_) => true,
            Subterm::Var(var) => var
                .as_free()
                .is_some_and(|free| propositions.contains_key(free)),
            _ => false,
        })
    }

    fn enter(&mut self, hint: Option<&str>, type_: Option<&Term>) -> Free {
        self.minted += 1;
        let binder = Free::local(10_000 + self.minted, hint);
        self.entered.push((binder, type_.cloned()));

        binder
    }

    fn leave(&mut self, count: usize) {
        let kept = self.entered.len() - count;
        self.entered.truncate(kept);
    }
}

fn binder(index: u32, hint: &str) -> Free {
    Free::local(u64::from(index), Some(hint))
}

fn nat_type() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

fn proofs(function: &Term) -> Vec<bool> {
    match &**function {
        Subterm::Func(Func { telescope }) => telescope.proofs(),
        other => panic!("not a function literal: {other:?}"),
    }
}

/// A function literal's binders say what the checker answered of them, each asked at its type under the binders before it: `(P: Prop, n: Nat, h: P) => n` marks `P`, at a sort, leaves `n`, and marks `h`, whose type is the variable standing for `P`.
#[test]
fn a_function_literals_binders_are_asked_under_the_binders_before_them() {
    let (p, n, h) = (binder(0, "P"), binder(1, "n"), binder(2, "h"));
    let function = Term::func(
        [(p, Term::prop()), (n, nat_type()), (h, Term::free_var(&p))],
        Term::free_var(&n),
    );
    let mut sorts = Sorts::default();

    let stated = function
        .stating_proofs_under(&mut sorts, &[])
        .expect("answers");

    assert_eq!(proofs(&stated), [true, false, true]);
    assert_eq!(stated, function, "a mark is no part of the term");
    assert!(sorts.entered.is_empty(), "every binder entered was left");
    assert!(
        matches!(&*sorts.asked[2], Subterm::Var(var) if var.as_free().is_some()),
        "the third binder's type was asked as the variable standing for the first: {:?}",
        sorts.asked[2]
    );
}

/// A `let`'s binders are asked too, each at its type under the bindings before it, and a function literal inside its tail under all of them.
#[test]
fn a_lets_binders_are_asked() {
    let (p, proof, n) = (binder(0, "P"), binder(1, "proof"), binder(2, "n"));
    let inner = Term::func([(n, nat_type())], Term::free_var(&n));
    let block = Term::let_block(
        vec![
            (p, Term::type_ground(), Term::prop()),
            (proof, Term::prop(), Term::prop()),
        ],
        inner,
    );
    let mut sorts = Sorts::default();

    let stated = block
        .stating_proofs_under(&mut sorts, &[])
        .expect("answers");

    let Subterm::Let(let_) = &*stated else {
        panic!("not a `let`: {stated:?}");
    };
    let tail = let_.tail();
    assert_eq!([tail.binds_proof(0), tail.binds_proof(1)], [true, true]);
    assert_eq!(proofs(tail.body()), [false]);
}

/// A scope inside a `let` reads the block's binders in the block's order: a literal in a binding's value and one in the tail each bind at the block's first binder, a proposition, and are asked at the variable standing for it, a binding of another type between them.
#[test]
fn a_scope_inside_a_let_reads_the_blocks_binders_in_its_order() {
    let [p, n, f, h, k] =
        [(0, "P"), (1, "n"), (2, "f"), (3, "h"), (4, "k")].map(|(index, hint)| binder(index, hint));
    let reads_p = |bound: Free| Term::func([(bound, Term::free_var(&p))], Term::free_var(&bound));
    let block = Term::let_block(
        vec![
            (p, Term::prop(), Term::prop()),
            (n, nat_type(), nat_type()),
            (f, Term::type_ground(), reads_p(h)),
        ],
        reads_p(k),
    );
    let mut sorts = Sorts::default();

    let stated = block
        .stating_proofs_under(&mut sorts, &[])
        .expect("answers");

    let Subterm::Let(let_) = &*stated else {
        panic!("not a `let`: {stated:?}");
    };
    let (bindings, tail) = (let_.bindings(), let_.tail());
    assert_eq!(proofs(bindings[2].value()), [true]);
    assert_eq!(proofs(tail.body()), [true]);
    assert!(sorts.entered.is_empty(), "every binder entered was left");
}

/// A function type's binders are entered and not asked: nothing substitutes at one, but a literal further in may name them, and is asked under the variable that stands for each.
#[test]
fn a_function_types_binders_are_entered_and_not_asked() {
    let (p, h) = (binder(0, "P"), binder(1, "h"));
    let inner = Term::func([(h, Term::free_var(&p))], Term::free_var(&h));
    let type_ = Term::func_type([(p, Term::prop())], inner);
    let mut sorts = Sorts::default();

    let stated = type_
        .stating_proofs_under(&mut sorts, &[])
        .expect("answers");

    let Subterm::FuncType(FuncType { telescope }) = &*stated else {
        panic!("not a function type: {stated:?}");
    };
    assert_eq!(telescope.proofs(), [false]);
    assert_eq!(proofs(telescope.terminal()), [true]);
    assert_eq!(sorts.asked.len(), 1, "only the literal's binder was asked");
}

/// A term the walk changes nothing in comes back the node it was, so its sharing and what its nodes had cached are kept.
#[test]
fn a_term_with_nothing_to_state_is_handed_back_as_it_was() {
    let n = binder(0, "n");
    let function = Term::func([(n, nat_type())], Term::free_var(&n));
    let applied = Term::apply(
        function,
        [Term::intrinsic(Intrinsic::Nat(crate::Nat::new(3usize)))],
    );

    let stated = applied
        .stating_proofs_under(&mut Sorts::default(), &[])
        .expect("answers");

    assert_eq!(stated.identity(), applied.identity());
}

/// A scope the walk does not read the types of is crossed under a variable of no type, and a literal under it is still asked: the arm below binds a payload, and the function inside it marks its parameter at a sort.
#[test]
fn a_literal_under_a_scope_of_unknown_types_is_still_asked() {
    let (scrutinee, payload, a) = (binder(0, "s"), binder(1, "x"), binder(2, "A"));
    let inner = Term::func([(a, Term::type_ground())], Term::free_var(&payload));
    let matched = Term::bool_match(Term::free_var(&scrutinee), nat_type(), inner.clone(), inner);
    let outer = Term::func([(payload, nat_type())], matched);

    let stated = outer
        .capture(&[&scrutinee])
        .stating_proofs_under(&mut Sorts::default(), &[Term::free_var(&scrutinee)])
        .expect("answers");

    let Subterm::Func(Func { telescope }) = &*stated else {
        panic!("not a function literal: {stated:?}");
    };
    let Subterm::Match(matched) = &**telescope.terminal() else {
        panic!("not a match: {:?}", telescope.terminal());
    };
    let mut literals = Vec::new();
    Subterm::Match(matched.clone()).any_child_term(&mut |child| {
        if matches!(&**child, Subterm::Func(_)) {
            literals.push(proofs(child));
        }
        false
    });
    assert_eq!(literals, [vec![true], vec![true]]);
}

/// A term named more than once under a binder is walked once there: in a chain of forty applications, each handing its line before to both its arguments, over `(h: P) => h`, the literal's binder is asked once, and the walk is the chain's length and not the tree's `2^40` leaves.
#[test]
fn a_term_under_a_binder_is_walked_once_however_often_it_is_named() {
    let (p, f, h) = (binder(0, "P"), binder(1, "f"), binder(2, "h"));
    let literal = Term::func([(h, Term::free_var(&p))], Term::free_var(&h));
    let chain = (0..40).fold(literal, |line, _| {
        Term::apply(Term::free_var(&f), [line.clone(), line])
    });
    let function = Term::func([(p, Term::prop()), (f, nat_type())], chain);
    let mut sorts = Sorts::default();

    let stated = function
        .stating_proofs_under(&mut sorts, &[])
        .expect("answers");

    assert_eq!(sorts.asked.len(), 3, "`P`, `f` and the literal's `h`");
    let Subterm::Func(Func { telescope }) = &*stated else {
        panic!("not a function literal: {stated:?}");
    };
    let mut line = telescope.terminal().clone();
    while let Subterm::Apply(apply) = &*line.clone() {
        line = apply.arguments[0].term.clone();
    }
    assert_eq!(proofs(&line), [true]);
}

/// One node under two binders is two terms: `(h: ⟨the binder around it⟩) => h` is asked again under each, and binds a proof under `P: Prop` and none under `n: Nat`, whichever is walked first.
#[test]
fn a_node_shared_by_two_scopes_is_asked_under_each() {
    let h = binder(0, "h");
    let literal = Term::func([(h, Term::var(Var::bound(0)))], Term::free_var(&h));
    let under = |type_: Term| {
        let telescope = Telescope::cons(
            Plicity::Explicit,
            type_,
            Scope::constant(One, Telescope::done(literal.clone())),
        );
        Term::from(Subterm::Func(Func { telescope }))
    };

    for proposition_first in [true, false] {
        let (first, second) = match proposition_first {
            true => (Term::prop(), nat_type()),
            false => (nat_type(), Term::prop()),
        };
        let pair = Term::apply(
            Term::free_var(&binder(1, "f")),
            [under(first), under(second)],
        );

        let stated = pair
            .stating_proofs_under(&mut Sorts::default(), &[])
            .expect("answers");

        let Subterm::Apply(apply) = &*stated else {
            panic!("not an application: {stated:?}");
        };
        let inner = [0, 1].map(|index| match &*apply.arguments[index].term {
            Subterm::Func(Func { telescope }) => proofs(telescope.terminal()),
            other => panic!("not a function literal: {other:?}"),
        });
        assert_eq!(inner, [vec![proposition_first], vec![!proposition_first]]);
    }
}

/// `(P: Prop, n: Nat, h: P) => n` under the names `names` gives it, its binders stating nothing.
fn written(names: [&str; 3]) -> Term {
    let [p, n, h] = [0, 1, 2].map(|index| binder(index, names[index as usize]));

    Term::func(
        [(p, Term::prop()), (n, nat_type()), (h, Term::free_var(&p))],
        Term::free_var(&n),
    )
}

/// A carried literal's binders state what its twin's do, and keep the names they were written with: `(P, n, h)` takes `[true, false, true]` from the same literal written `(Q, m, k)` and stated.
#[test]
fn a_carried_literal_states_what_its_twin_states_under_its_own_names() {
    let incoming = written(["P", "n", "h"]);
    let stated = written(["Q", "m", "k"])
        .stating_proofs_under(&mut Sorts::default(), &[])
        .expect("answers");
    assert_eq!(incoming, stated, "twins but for their labels");

    let carried = incoming.with_proofs_of(&stated);

    let Subterm::Func(Func { telescope }) = &*carried else {
        panic!("not a function literal: {carried:?}");
    };
    assert_eq!(telescope.proofs(), [true, false, true]);
    assert_eq!(telescope.labels(), ["P", "n", "h"]);
}

/// A carried `let` states what its twin's binders state, and a literal in its tail and one at the head of an application in a binding's value are carried as well.
#[test]
fn a_carried_lets_binders_and_the_literals_under_it_state_what_its_twins_do() {
    let block = |names: [&str; 3]| {
        let [p, proof, x] = [0, 1, 2].map(|index| binder(index, names[index as usize]));
        let applied = Term::apply(written(names), [Term::prop()]);

        Term::let_block(
            vec![
                (p, Term::type_ground(), Term::prop()),
                (proof, Term::prop(), applied),
            ],
            Term::func([(x, Term::prop())], Term::free_var(&x)),
        )
    };
    let incoming = block(["P", "proof", "x"]);
    let stated = block(["Q", "lemma", "y"])
        .stating_proofs_under(&mut Sorts::default(), &[])
        .expect("answers");
    assert_eq!(incoming, stated, "twins but for their labels");

    let carried = incoming.with_proofs_of(&stated);

    let Subterm::Let(let_) = &*carried else {
        panic!("not a `let`: {carried:?}");
    };
    let (bindings, tail) = (let_.bindings(), let_.tail());
    assert_eq!([tail.binds_proof(0), tail.binds_proof(1)], [true, true]);
    assert_eq!(proofs(tail.body()), [true]);
    let Subterm::Apply(apply) = &**bindings[1].value() else {
        panic!("not an application: {:?}", bindings[1].value());
    };
    assert_eq!(proofs(&apply.head), [true, false, true]);
}

/// A term whose marks agree with its twin's comes back the node it was, though the two are no one node.
#[test]
fn a_carried_term_whose_marks_agree_is_handed_back_as_it_was() {
    let stating = |names| {
        written(names)
            .stating_proofs_under(&mut Sorts::default(), &[])
            .expect("answers")
    };
    let (incoming, stated) = (stating(["P", "n", "h"]), stating(["Q", "m", "k"]));
    assert_ne!(incoming.identity(), stated.identity());

    assert_eq!(
        incoming.with_proofs_of(&stated).identity(),
        incoming.identity()
    );
}

/// A carried group's members state what their twins' do: a member whose body is a literal takes its twin's marks.
#[test]
fn a_carried_groups_members_state_what_their_twins_do() {
    let group = |body: Term| {
        RecGroup::closing(vec![RecMember {
            label: binder(9, "member"),
            type_: Term::type_ground(),
            body,
        }])
    };
    let incoming = group(written(["P", "n", "h"]));
    let stated = group(
        written(["Q", "m", "k"])
            .stating_proofs_under(&mut Sorts::default(), &[])
            .expect("answers"),
    );
    assert_eq!(incoming, stated, "twins but for their labels");

    let carried = incoming.with_proofs_of(&stated);

    let member = carried.iter().next().expect("one member");
    assert_eq!(proofs(member.body.body()), [true, false, true]);
}
