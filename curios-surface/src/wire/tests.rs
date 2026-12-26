use {super::*, curios_module::SYNTAX, std::collections::BTreeSet};

/// A type is read back as the word that makes it, for every type the wire's words write: what a call crosses as is what its declaration was written as.
#[test]
fn every_wire_type_is_read_back_off_the_type_it_stands_for() {
    for wire in wire_types() {
        assert_eq!(wire_type(&wire_term(&wire, &SYNTAX), &SYNTAX), Some(wire));
    }

    // The words are all of them: each spelling the wire states is among the types read, one that takes an element at every element.
    let spelled = wire_types()
        .map(|wire| wire.word())
        .collect::<BTreeSet<_>>();
    assert_eq!(spelled, WireType::words().collect::<BTreeSet<_>>());
    assert_eq!(
        wire_types().count(),
        WireType::words().filter_map(WireType::read).count()
            + WireType::words().filter_map(WireType::elemented).count() * WireLeaf::ALL.len()
    );
}

/// A type the wire has no word for is read as none, a list of lists and a proposition among them.
#[test]
fn a_type_no_word_writes_is_read_as_none() {
    let list = |element: Term| Term::intrinsic(Intrinsic::ListType(element));

    for type_ in [
        list(list(Term::intrinsic(Intrinsic::NatType))),
        list(Term::intrinsic(Intrinsic::ByteType)),
        Term::tuple_type_unit(),
        Term::prop(),
        Term::intrinsic(Intrinsic::io_type(Term::intrinsic(Intrinsic::NatType))),
    ] {
        assert_eq!(wire_type(&type_, &SYNTAX), None, "{type_:?}");
    }
}
