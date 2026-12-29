//! The reading door: each entry asked of terms the certifier accepted.

use {
    crate::{test_support::*, *},
    curios_common::{Authored, fill},
    curios_core::{Cost, Free, Global, InductType, ReduceError, Subterm, Term},
    curios_rules::Erased,
    std::cell::RefCell,
};

fn certifier() -> Certifier<'static> {
    Certifier::new(100_000)
}

/// `Ix : (Nat) -> Type` with `z : Ix(0)` and `s(p : Nat) : Ix(p + 1)`.
const IX: &str = r#"
induct /Ix: (i: #NatType) -> pub Type
| z(): (0)
| s(p: #NatType): (#Nat(Succ(1, p)))
end
"#;

/// [`IX`] declared in `certifier`, by its name.
fn declare_ix(certifier: &mut Certifier) -> Global {
    declared(certifier, IX);

    Global::Authored(Authored::from(["Ix"]))
}

/// The family occurrence `occurrence` is, as a reader enters an arm of it.
fn induct_type(occurrence: &Term) -> InductType {
    match &**occurrence {
        Subterm::InductType(occurrence) => occurrence.clone(),
        _ => panic!("a family occurrence: {occurrence:?}"),
    }
}

/// The term naming `local`, a local the certifier minted, written by its identity under `word`.
fn named(local: &Free, word: &str) -> String {
    fill!(
        "#{binding = Free(${index})} ${word}",
        index = local.index(),
        word
    )
}

/// Reduction to a head is the certifier's: a function the certifier accepted, applied, reduces to what it returns.
#[test]
fn a_reader_reduces_a_term_to_its_head() {
    let mut certifier = certifier();
    let term = term("((x: #NatType) => x)(3)");
    assert_eq!(infer(&mut certifier, &term), Ok(self::term("#NatType")));

    assert_eq!(
        certifier.read(|reader| reader.head(&term)),
        Ok(self::term("3"))
    );
}

/// A neutral's type, and a type former's sort, are what the certifier infers.
#[test]
fn a_reader_infers_a_neutrals_type_and_a_types_sort() {
    let mut certifier = certifier();
    let (_, call) = opened(
        &mut certifier,
        "(f: (m: #NatType) -> #BoolType, n: #NatType) => f(n)",
    );

    certifier.read(|reader| {
        assert_eq!(reader.infer(&call), Ok(term("#BoolType")));
        assert_eq!(reader.infer(&term("#NatType")), Ok(term("Type")));
    });
}

/// A value's half is classified as the certifier classifies what erasure deletes: a proof at a proposition, a type at a sort, and neither at `Nat`.
#[test]
fn a_reader_classifies_a_types_values_as_the_certifier_does() {
    let mut certifier = certifier();
    let (_, proposition) = opened(&mut certifier, "(P: Prop) => P");

    certifier.read(|reader| {
        assert_eq!(reader.erased(&proposition), Ok(Some(Erased::Proof)));
        assert_eq!(reader.erased(&term("Prop")), Ok(Some(Erased::Type)));
        assert_eq!(reader.erased(&term("#NatType")), Ok(None));
    });
}

/// A case stands for its value inside its arm, as the arm is checked under it, and nowhere after: a variable scrutinee bound to the value, and an expression's equation recorded.
#[test]
fn a_case_stands_for_its_value_within_its_arm() {
    let mut certifier = certifier();
    let (_, both) = opened(
        &mut certifier,
        "(b: #BoolType, f: (m: #NatType) -> #BoolType, n: #NatType) => (b, f(n))",
    );
    let [variable, call] = <[Term; 2]>::try_from(components(&both)).expect("two terms");
    let goal = term("#NatType");

    certifier.read(|reader| {
        for (scrutinee, value) in [(&variable, term("true")), (&call, term("false"))] {
            let read = reader.arm(
                scrutinee,
                &goal,
                Arm::Literal(&value),
                &[],
                false,
                |reader, goal| (reader.head(scrutinee), goal.clone()),
            );

            assert_eq!(read, Ok(Some((Ok(value), goal.clone()))));
            assert_eq!(reader.head(scrutinee), Ok(scrutinee.clone()));
        }
    });
}

/// An arm is entered as it is checked: the payload under the reader's binders, the goal read at the case's targets and value, the index the case forces solved and the scrutinee standing for the value. An arm whose indices clash is none, and nothing in it is read.
#[test]
fn a_reader_enters_an_arm_as_it_is_checked() {
    let mut certifier = certifier();
    declare_ix(&mut certifier);
    let [b, subject, five, at_b] = under(
        &mut certifier,
        "b: #NatType, subject: #{node = InductType} /Ix()(b), five: #{node = InductType} /Ix()(5)",
        "b, subject, five, #{node = InductType} /Ix()(b)",
    );
    let q = certifier.fresh(Some("q"));
    let (successor, value) = (
        term(&fill!("#Nat(Succ(1, ${q}))", q = named(&q, "q"))),
        term(&fill!("#{node = Variant} /Ix/s(${q})", q = named(&q, "q"))),
    );
    let at_five = induct_type(&term("#{node = InductType} /Ix()(5)"));

    certifier.read(|reader| {
        let read = reader.arm(
            &subject,
            &at_b,
            Arm::Constructor {
                family: &induct_type(&at_b),
                tag: &"s".into(),
            },
            &[q],
            false,
            |reader, goal| (goal.clone(), reader.head(&b), reader.head(&subject)),
        );
        let goal = term(&fill!(
            "#{node = InductType} /Ix()(#Nat(Succ(1, ${q})))",
            q = named(&q, "q")
        ));
        assert_eq!(read, Ok(Some((goal, Ok(successor), Ok(value)))));

        let read = reader.arm(
            &five,
            &at_b,
            Arm::Constructor {
                family: &at_five,
                tag: &"z".into(),
            },
            &[],
            false,
            |_, _| unreachable!("an arm whose indices clash is read by nobody"),
        );
        assert_eq!(read, Ok(None::<()>));
    });
}

/// An arm at another case than the one its scrutinee already stands at is typed by nobody, so a reader is handed none: here the second match on a variable an enclosing arm settled.
#[test]
fn a_reader_is_handed_no_arm_its_scrutinee_rules_out() {
    let mut certifier = certifier();
    let (_, variable) = opened(&mut certifier, "(b: #BoolType) => b");
    let goal = term("#NatType");
    let (yes, no) = (term("true"), term("false"));

    certifier.read(|reader| {
        let nested = reader.arm(
            &variable,
            &goal,
            Arm::Literal(&yes),
            &[],
            false,
            |reader, goal| {
                [&yes, &no].map(|value| {
                    reader
                        .arm(&variable, goal, Arm::Literal(value), &[], false, |_, _| ())
                        .map(|read| read.is_some())
                })
            },
        );

        assert_eq!(nested, Ok(Some([Ok(true), Ok(false)])));
    });
}

/// A binding is read by value, a fresh binder names nothing in scope, and the binding goes with its frame.
#[test]
fn a_reader_binds_a_fresh_local_within_its_frame() {
    let mut certifier = certifier();
    let (locals, _) = opened(&mut certifier, "(x: #NatType) => x");

    certifier.read(|reader| {
        let y = reader.fresh(Some("y"));
        assert_ne!(y, locals[0]);
        let named_y = term(&named(&y, "y"));
        reader.scoped(|reader| {
            reader.bind(&y, &term("#NatType"), &term("2"));
            assert_eq!(reader.head(&named_y), Ok(term("2")));
        });
        assert_eq!(reader.head(&named_y), Ok(named_y.clone()));
    });
}

/// An environment that keeps each question it was asked, in the order they came: a name, and whether its body was asked for.
struct Heard<'e> {
    environment: &'e dyn Environment,
    asked: RefCell<Vec<(Global, bool)>>,
}

impl Environment for Heard<'_> {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        self.asked.borrow_mut().push((*name, false));

        self.environment.signature(name)
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        self.asked.borrow_mut().push((*name, true));

        self.environment.body(name)
    }

    fn believed(&self, name: &Global) -> bool {
        self.environment.believed(name)
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        self.environment.reached(name)
    }
}

/// The lookups read the environment the certifier is lent: a family's declaration by its signature, and a definition's body where a reduction opens it. Each is asked once for a declaration read, however often it is looked up, and again for the next, so whoever notes what is asked notes what each declaration read, whatever the one before it did.
#[test]
fn what_a_reader_looks_up_is_asked_once_for_each_declaration_it_reads() {
    let module = read_module(&format!("{IX}\ndef /three: #NatType = 3;"));
    let mut recheck = Recheck::default();
    assert!(recheck.judge(&module, Making::within(100_000)).is_ok());
    let [family, name] = ["Ix", "three"].map(|name| Global::Authored(Authored::from([name])));

    let heard = Heard {
        environment: &recheck,
        asked: RefCell::new(Vec::new()),
    };
    Certifier::over(100_000, &heard).read(|reader| {
        for _ in 0..2 {
            reader.restore_budget();
            for _ in 0..2 {
                assert!(reader.induct_decl(&family).is_some());
                assert_eq!(reader.head(&term("/three")), Ok(term("3")));
            }

            assert_eq!(heard.asked.take(), [(family, false), (name, true)]);
        }
    });
}

/// A reader spends the certifier's budget, and restores it as a declaration's judgment starts on it.
#[test]
fn a_reader_spends_and_restores_the_certifiers_budget() {
    let mut certifier = Certifier::new(1);

    certifier.read(|reader| {
        assert!(reader.spend(Cost::STEP).is_ok());
        assert!(matches!(
            reader.spend(Cost::STEP),
            Err(ReduceError::Exhausted { .. })
        ));
        reader.restore_budget();
        assert!(reader.spend(Cost::STEP).is_ok());
    });
}

/// An arm whose scrutinee computes to another case is one the check may have withdrawn: a reader told that the item's judgment withdrew one is handed none, and one told that it withdrew none computes nothing and reads the arm.
#[test]
fn a_reader_is_handed_no_arm_the_check_may_have_withdrawn() {
    let mut certifier = certifier();
    let scrutinee = term(
        "((b: #BoolType) => #{goal = #BoolType} match b | false => true | true => false end)(true)",
    );
    let (goal, other) = (term("#NatType"), term("true"));

    certifier.read(|reader| {
        for (withdrew, read) in [(true, None), (false, Some(()))] {
            assert_eq!(
                reader.arm(
                    &scrutinee,
                    &goal,
                    Arm::Literal(&other),
                    &[],
                    withdrew,
                    |_, _| ()
                ),
                Ok(read),
                "withdrew: {withdrew}"
            );
        }
    });
}

/// The question has a budget of its own: one that outruns it is refused as exhausted, with the arm unread, and leaves the reader what it had. The scrutinee counts a literal down to `false`, past the budget.
#[test]
fn a_question_that_outruns_its_budget_is_refused_and_leaves_the_readers_own() {
    let mut certifier = Certifier::new(20_000);
    declared(
        &mut certifier,
        "#{rec = /down}\ndef /down: (n: #NatType) -> #BoolType = (n: #NatType) => #{goal = #BoolType} match n | 0 => false | pred + 1 => /down(pred) end;",
    );
    let counted = term("/down(50000)");
    let (goal, other) = (term("#NatType"), term("true"));

    certifier.read(|reader| {
        let asked = reader.arm(&counted, &goal, Arm::Literal(&other), &[], true, |_, _| ());
        assert!(
            matches!(asked, Err(Error::Reduce(ReduceError::Exhausted { .. }))),
            "{asked:?}"
        );
        assert!(
            reader.consumed().units() < 10_000,
            "the question spent the reader's own budget"
        );

        assert_eq!(
            reader.arm(&counted, &goal, Arm::Literal(&other), &[], false, |_, _| ()),
            Ok(Some(()))
        );
    });
}

/// Facts contradict where one scrutinee, read by the others, is another case than it assumes. Two spellings that may be one value contradict nothing, nor do two scrutinees that may differ, nor two proofs, which irrelevance holds one. An equation over a variable a later arm solves is read at the solution, which it may agree with or not.
#[test]
fn a_reader_is_told_whether_the_facts_it_stands_under_contradict() {
    for (facts, contradict) in [
        ([("f(n)", "0"), ("f(n)", "#Nat(Succ(1, k))")], true),
        ([("f(n)", "2"), ("f(n)", "1")], true),
        ([("f(n)", "1"), ("f(n)", "#Nat(Succ(1, k))")], false),
        ([("f(n)", "1"), ("f(k)", "0")], false),
        ([("p(n)", "/Or/left()"), ("p(n)", "/Or/right()")], false),
        ([("#NatEql(n, 3)", "true"), ("n", "3")], false),
        ([("#NatEql(n, 3)", "true"), ("n", "0")], true),
        (
            [
                ("/wrap(f(n))", "#{node = Variant} /Held/held(0)"),
                ("f(n)", "3"),
            ],
            true,
        ),
        (
            [
                ("/wrap(f(n))", "#{node = Variant} /Held/held(3)"),
                ("f(n)", "3"),
            ],
            false,
        ),
    ] {
        let mut certifier = certifier();
        declared(
            &mut certifier,
            "induct /Or: pub Prop\n| left()\n| right()\nend\n\n\
             induct /Held: pub Type\n| held(n: #NatType)\nend\n\n\
             def /wrap: (n: #NatType) -> #{node = InductType} /Held() = (n: #NatType) => #{node = Variant} /Held/held(n);",
        );
        let [(one, its_case), (other, others_case)] = facts;
        let (_, stated) = opened(
            &mut certifier,
            &fill!(
                "(f: (m: #NatType) -> #NatType, p: (m: #NatType) -> #{node = InductType} /Or(), n: #NatType, k: #NatType) => (${one}, ${its_case}, ${other}, ${others_case})",
                one,
                its_case,
                other,
                others_case
            ),
        );
        for fact in components(&stated).chunks(2) {
            certifier
                .refine(fact[0].clone(), fact[1].clone())
                .expect("a fact is recorded");
        }

        assert_eq!(
            certifier.read(|reader| reader.contradicts()),
            Ok(contradict),
            "{facts:?}"
        );
    }
}
