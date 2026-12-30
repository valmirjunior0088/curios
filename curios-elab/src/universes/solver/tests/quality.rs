//! Quality metavariables: what unifying two decides, what a rollback takes back, and what a closing leaves.

use {
    crate::universes::solver::{RecordAt, UniverseSolver},
    curios_core::{Quality, QualityParam},
};

/// The solver of a declaration that wrote `count` sorts, with the quality of each.
fn writing(count: usize) -> (UniverseSolver, Vec<Quality>) {
    let mut solver = UniverseSolver::new(0);
    let written = (0..count).map(|_| solver.written_quality(None)).collect();

    (solver, written)
}

#[test]
fn an_unsolved_quality_is_solved_to_the_one_it_is_held_to() {
    let mut solver = UniverseSolver::new(0);
    let quality = solver.fresh_quality();

    assert!(solver.unify_qualities(quality, Quality::Prop, None));
    assert_eq!(solver.quality(quality), Quality::Prop);
}

#[test]
fn two_qualities_that_state_different_sorts_are_not_held_one() {
    let mut solver = UniverseSolver::new(0);
    let quality = solver.fresh_quality();

    assert!(solver.unify_qualities(quality, Quality::Prop, None));
    assert!(!solver.unify_qualities(quality, Quality::Type, None));
    assert!(!solver.unify_qualities(Quality::Type, Quality::Prop, None));
    assert_eq!(solver.quality(quality), Quality::Prop);
}

#[test]
fn two_unsolved_qualities_held_one_are_decided_together() {
    let mut solver = UniverseSolver::new(0);
    let this = solver.fresh_quality();
    let that = solver.fresh_quality();

    assert!(solver.unify_qualities(this, that, None));
    assert!(solver.unify_qualities(that, Quality::Prop, None));
    assert_eq!(solver.quality(this), Quality::Prop);
}

#[test]
fn a_rollback_takes_back_the_qualities_solved_since_its_mark() {
    let mut solver = UniverseSolver::new(0);
    let before = solver.fresh_quality();
    let after = solver.fresh_quality();
    assert!(solver.unify_qualities(before, Quality::Type, None));

    let mark = solver.mark();
    assert!(solver.unify_qualities(after, Quality::Prop, None));
    solver.rollback(mark);
    solver.commit(mark);

    assert_eq!(solver.quality(before), Quality::Type);
    assert_eq!(solver.quality(after), after);
    assert!(solver.unify_qualities(after, Quality::Type, None));
}

#[test]
fn a_quality_nothing_decided_closes_as_a_types() {
    let mut solver = UniverseSolver::new(0);
    let decided = solver.fresh_quality();
    let open = solver.fresh_quality();
    assert!(solver.unify_qualities(decided, Quality::Prop, None));

    solver.default_qualities();

    assert_eq!(solver.quality(decided), Quality::Prop);
    assert_eq!(solver.quality(open), Quality::Type);
}

#[test]
fn solving_a_quality_moves_the_state_a_cache_is_filed_under() {
    let mut solver = UniverseSolver::new(0);
    let quality = solver.fresh_quality();
    let before = solver.state_token();

    assert!(solver.unify_qualities(quality, Quality::Prop, None));

    assert!(!solver.state_token().requires_the_same_as(&before));
}

/// A join noted moves the state, and a rollback that withdraws it is told from one that withdrew nothing; no level is required by it.
#[test]
fn noting_a_join_moves_the_state_and_requires_no_level() {
    let (mut solver, written) = writing(2);
    let before = solver.state_token();
    let mark = solver.mark();
    solver.joined_quality(&written, RecordAt::Written(None));

    assert_ne!(solver.state_token(), before);
    assert!(solver.state_token().requires_the_same_as(&before));

    solver.rollback(mark);
    solver.commit(mark);
    assert_eq!(solver.state_token(), before);
}

#[test]
fn a_written_sort_nothing_decides_closes_as_a_parameter() {
    let (mut solver, written) = writing(2);

    assert_eq!(solver.generalize_qualities(), Ok(2));
    assert_eq!(solver.quality(written[0]), Quality::Param(QualityParam(0)));
    assert_eq!(solver.quality(written[1]), Quality::Param(QualityParam(1)));
}

#[test]
fn two_written_sorts_held_one_close_as_one_parameter() {
    let (mut solver, written) = writing(2);
    assert!(solver.unify_qualities(written[0], written[1], None));

    assert_eq!(solver.generalize_qualities(), Ok(1));
    assert_eq!(solver.quality(written[0]), Quality::Param(QualityParam(0)));
    assert_eq!(solver.quality(written[1]), Quality::Param(QualityParam(0)));
}

#[test]
fn an_invented_quality_held_to_a_written_one_is_its_parameter() {
    let (mut solver, written) = writing(1);
    let invented = solver.fresh_quality();
    assert!(solver.unify_qualities(written[0], invented, None));

    assert_eq!(solver.generalize_qualities(), Ok(1));
    assert_eq!(solver.quality(invented), Quality::Param(QualityParam(0)));
}

#[test]
fn an_invented_quality_is_solved_to_the_written_sort_it_is_held_one_with() {
    // Whichever side the written one stands on, so what is held one with a written `Sort` ends in a written one.
    for written_first in [true, false] {
        let (mut solver, written) = writing(1);
        let invented = solver.fresh_quality();
        let (this, that) = match written_first {
            true => (written[0], invented),
            false => (invented, written[0]),
        };

        assert!(solver.unify_qualities(this, that, None));
        assert_eq!(solver.quality(invented), written[0]);
        assert_eq!(solver.quality(written[0]), written[0]);
    }
}

#[test]
fn a_written_sort_a_term_decided_is_read_through_what_is_held_one_with_it() {
    let (mut solver, written) = writing(2);
    let (beside, apart) = (solver.fresh_quality(), solver.fresh_quality());
    assert!(solver.unify_qualities(beside, written[0], None));
    assert_eq!(solver.written_decision(beside), None);

    assert!(solver.unify_qualities(beside, Quality::Prop, None));
    assert!(solver.unify_qualities(apart, Quality::Prop, None));

    // No term's check was recorded as deciding it, so the decision is known and its place is not.
    assert_eq!(solver.written_decision(written[0]), Some(None));
    assert_eq!(solver.written_decision(beside), Some(None));
    // A quality the elaboration invented and decided is no written `Sort`, and neither is a written one nothing decided or a sort stated outright.
    assert_eq!(solver.written_decision(apart), None);
    assert_eq!(solver.written_decision(written[1]), None);
    assert_eq!(solver.written_decision(Quality::Prop), None);
}

#[test]
fn an_invented_quality_alone_is_no_parameter() {
    let mut solver = UniverseSolver::new(0);
    let invented = solver.fresh_quality();

    assert_eq!(solver.generalize_qualities(), Ok(0));
    assert_eq!(solver.quality(invented), invented);
}

#[test]
fn a_written_sort_its_declaration_decides_is_refused_with_what_it_is() {
    let (mut solver, written) = writing(1);
    let between = solver.fresh_quality();
    assert!(solver.unify_qualities(written[0], between, None));
    assert!(solver.unify_qualities(between, Quality::Prop, None));

    let decided = solver
        .generalize_qualities()
        .expect_err("the declaration decided the sort it wrote");
    assert_eq!(decided.sort, Quality::Prop);
}

#[test]
fn a_record_over_two_written_sorts_is_found_where_both_close_as_parameters() {
    let (mut solver, written) = writing(2);
    solver.joined_quality(&written, RecordAt::Written(None));

    assert_eq!(solver.generalize_qualities(), Ok(2));
    assert_eq!(solver.open_quality_join(), Some(None));
}

#[test]
fn a_record_over_two_written_sorts_held_one_is_over_one() {
    let (mut solver, written) = writing(2);
    solver.joined_quality(&written, RecordAt::Written(None));
    assert!(solver.unify_qualities(written[0], written[1], None));

    assert_eq!(solver.generalize_qualities(), Ok(1));
    assert_eq!(solver.open_quality_join(), None);
}

#[test]
fn a_rollback_forgets_the_records_noted_since_its_mark() {
    let (mut solver, written) = writing(2);

    let mark = solver.mark();
    solver.joined_quality(&written, RecordAt::Written(None));
    solver.rollback(mark);
    solver.commit(mark);

    assert_eq!(solver.generalize_qualities(), Ok(2));
    assert_eq!(solver.open_quality_join(), None);
}

#[test]
fn a_record_over_two_open_qualities_is_what_they_come_to() {
    for (second, record) in [
        (Quality::Prop, Quality::Prop),
        (Quality::Type, Quality::Type),
    ] {
        let mut solver = UniverseSolver::new(0);
        let fields = [solver.fresh_quality(), solver.fresh_quality()];
        let joined = solver.joined_quality(&fields, RecordAt::Read);
        assert_eq!(solver.joined_quality(&fields, RecordAt::Read), joined);

        assert!(solver.unify_qualities(fields[0], Quality::Prop, None));
        assert!(solver.unify_qualities(fields[1], second, None));
        assert_eq!(solver.quality(joined), record);
    }
}

#[test]
fn a_record_held_to_a_type_blames_no_field_for_what_the_whole_is() {
    let mut solver = UniverseSolver::new(0);
    let fields = [solver.fresh_quality(), solver.fresh_quality()];
    let joined = solver.joined_quality(&fields, RecordAt::Read);
    assert!(solver.unify_qualities(joined, Quality::Type, None));
    assert!(solver.unify_qualities(fields[0], Quality::Prop, None));

    // The other field is left open, and may still be what makes the record a type.
    assert_eq!(solver.quality(fields[1]), fields[1]);
    assert_eq!(solver.propositions_held_to_a_type(), None);
    assert!(solver.unify_qualities(fields[1], Quality::Prop, None));
    assert_eq!(solver.propositions_held_to_a_type(), Some(None));
}

#[test]
fn a_written_sort_beside_a_proposition_is_a_type_where_their_record_is() {
    let (mut solver, written) = writing(1);
    let fields = [written[0], solver.fresh_quality()];
    let joined = solver.joined_quality(&fields, RecordAt::Read);
    assert!(solver.unify_qualities(joined, Quality::Type, None));
    assert!(solver.unify_qualities(fields[1], Quality::Prop, None));

    assert_eq!(solver.quality(written[0]), Quality::Type);
}

#[test]
fn a_record_held_to_a_proposition_is_over_propositions() {
    let mut solver = UniverseSolver::new(0);
    let fields = [solver.fresh_quality(), solver.fresh_quality()];
    let joined = solver.joined_quality(&fields, RecordAt::Read);
    let mark = solver.mark();
    assert!(solver.unify_qualities(joined, Quality::Prop, None));
    assert_eq!(
        fields.map(|field| solver.quality(field)),
        [Quality::Prop; 2]
    );

    solver.rollback(mark);
    solver.commit(mark);
    assert_eq!(fields.map(|field| solver.quality(field)), fields);
}
