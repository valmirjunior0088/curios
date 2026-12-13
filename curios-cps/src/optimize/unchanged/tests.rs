use {super::*, crate::test_support::*};

#[test]
fn a_pass_that_changed_nothing_holds_until_the_module_is_written() {
    let mut module = module_with(|module| module.add_node(halt_zero()));
    let mut unchanged = Unchanged::default();
    assert!(!unchanged.holds("pass", &module));

    unchanged.file("pass", module.generation());
    assert!(unchanged.holds("pass", &module));
    assert!(!unchanged.holds("another", &module));

    module.reserve_node();
    assert!(!unchanged.holds("pass", &module));
}

#[test]
fn a_pass_forgotten_is_run_again_over_the_module_it_left() {
    let module = module_with(|module| module.add_node(halt_zero()));
    let mut unchanged = Unchanged::default();
    unchanged.file("pass", module.generation());
    unchanged.forget("pass");

    assert!(!unchanged.holds("pass", &module));
}
