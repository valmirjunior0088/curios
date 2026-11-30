# Conversion is transitive through an arm compared with no type

[Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md) holds conversion transitive. A pair its position hands no type, or one still stuck, is compared at the type a lookup gives it, and the law audit's table of parted rows is empty. A rule of the old reading is left: a literal's eta is still taken by its shape, against a neutral that no lookup types. Its next step is stage 5, a delivery.

## What is left today

- **The literal's eta by its shape.** Both checkers take a lambda, a tuple or a struct literal against any term whose head does not show its type, where the goal's type is no former and no lookup types that term (the certifier's `function_eta`, `tuple_eta` and `struct_eta`, the elaborator's `eta_expand_func`, `eta_expand_tuple` and `eta_expand_struct`). No checked term reaches it, since a lookup types every neutral, a local group by its stuck tail among them. It compares two sides nothing holds to one type, so what stands between it and an admitting flaw is a lookup that answers everywhere.

## Decisions settled

- **The literal's eta by its shape goes**, with the classifiers that say which head shows its type (`Subterm::shows_its_type` and `Intrinsic::shows_its_type`). `Intrinsic::stated_type` stays, for the lookup.
- **The elaborator keeps it only where the type is still stuck on an unsolved metavariable**, where the literal may be what solves it.
- **At a struct not yet judged**, met inside its own declaration, a literal is still opened against a neutral, its type being the goal's, and what the struct's shape decides of two neutrals is still read (`one_inhabitant`).

## Stages

5. **The shape rule goes**, in both checkers, with both `shows_its_type` classifiers. Check: the table stays empty, the unit tests that put a neutral no scope types to conversion are restated over one that is typed, and the local group's expansion is refused with its lookup removed.

## Verification

`cargo xtask compiler test --package curios --package curios-core --package curios-cert --package curios-elab --package curios-prelude`, the law audit among it; `/std` certified by the build; `tests::runaways` inside its budgets; `cargo xboard report`, every fixed ticket still refused; and each rule mutation-checked. Figures the change may have moved: the bench's `runaway_measurements` and `nested_operation_measurements`, retaken by no stage.

## Retirement

[Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md) drops the literal's eta by its shape and the reasons that rest on it. The module documentation of both `convert.rs` files and `curios-core`'s classifiers say the same. Then this file is deleted, and its number left free.
