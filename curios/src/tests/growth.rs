//! What a program costs to compile as it grows.
//!
//! A growth is an ordinary program written along one axis an author grows: longer, wider, deeper, under more binders, or holding a larger literal. Doubling one should at most double what each stage does, and change no verdict, which is `documentation/design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md`'s rule; that its depth costs only memory is `documentation/design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md`'s, and that its module validates at any size is `curios/src/compile.rs`'s.
//!
//! A growth that compiles past the size a stage once refused or never answered at is a fixture here; the bench's `growth_slopes` (`xbench/src/measurements/growth.rs`) counts what each stage does at three sizes and holds every growth to it.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_core::{DEFAULT_BUDGET, looks},
    curios_native::test_support::*,
    curios_pipeline::{Judging, compile_with_prelude, test_support::*},
    curios_surface::{Entrypoint, RootSource},
    std::fmt::Write,
};

/// `size` constant prints at a program's top level, each of its own line, `line 1` to `line {size}`: the chain a program writes where `Growth::Statements` writes one in a function's body.
fn printed_lines(size: usize) -> String {
    let lines = (1..size)
        .map(|line| fill!("let () = print(\"line ${line}\\n\")!;\n", line))
        .collect::<String>();
    fill!(
        "use /std/{print}\n\n${lines}print(\"line ${size}\\n\")\n",
        lines,
        size,
    )
}

/// Whether `source` compiles through every stage — Binaryen and Cranelift included — with what it is refused for where it does not.
fn compiles(source: &str) -> Result<(), String> {
    compile(source).map(|_| ())
}

/// Whether `source` is lowered and elaborated, with what it is refused for where it is not: what a fixture holding elaboration's own cost asks, the stages after it being other fixtures'.
fn elaborates(source: &str) -> Result<(), String> {
    elaborates_within(source, DEFAULT_BUDGET)
}

/// [`elaborates`], each declaration of `source` spending at most `budget` units: what a fixture holding a growth's cost under the default budget asks, where the default would answer a cost that grows past its size.
fn elaborates_within(source: &str, budget: u64) -> Result<(), String> {
    let entrypoint = source
        .parse::<Entrypoint>()
        .map_err(|error| error.format())?;
    typecheck_with_prelude(
        &Judging {
            budget,
            ..Judging::default()
        },
        &entrypoint,
        &RootSource::none(),
    )
    .map(|_| ())
    .map_err(|refused| format!("{refused:?}"))
}

/// `f(n)`, `size` calls of `step` in its body, each at the answer of the one before it, ending in the sum of every answer: each stays live to the end.
fn kept_calls(size: usize) -> String {
    let mut body = "def step(n: Nat) -> Nat =>\n    match n | 0 => 1 | m + 1 => (step(m) * 3 + 1) % 1000003 end;\n\ndef f(n: Nat) -> Nat =>\n    let x0 = n;\n".to_string();
    for index in 1..=size {
        writeln!(body, "    let x{index} = step(x{});", index - 1).expect("a string takes a line");
    }
    let sum = joined((0..=size).map(|index| format!("x{index}")), " + ");
    writeln!(body, "    {sum};").expect("a string takes a line");
    program(&body, "f(a)")
}

/// The module `source` is emitted as, in its text form.
fn emitted_text(source: &str) -> String {
    let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");
    let (module, _) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("the fixture compiles");

    module.to_string()
}

/// The most locals any function of the module `source` is emitted as holds.
fn most_locals(source: &str) -> usize {
    let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");
    let (mut module, _) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("the fixture compiles");
    module
        .funcs_mut()
        .map(|(_, function)| function.locals.len())
        .max()
        .unwrap_or(0)
}

/// Whether `source` is emitted as a module the engine validates, with what it is refused for where it is not: what a fixture holding the emitter to the engine's limits asks.
fn emits(source: &str) -> Result<(), String> {
    let entrypoint = source
        .parse::<Entrypoint>()
        .map_err(|error| error.format())?;
    let (module, _) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )?;
    let engine = test_engine();
    let bytes = curios_wasm::to_bytes(&module, curios_wasm::Names::Written)
        .map_err(|exceeded| exceeded.to_string())?;

    curios_native::validate(engine, &bytes).map_err(|error| error.to_string())
}

/// Elaboration takes a deep expression in its size: a left-leaning and a right-nested chain of ten thousand operators, whose recorded terms are each other's subterms and are zonked in one pass, and a thousand nested list literals, whose levels are a chain of solutions zonked once along it.
#[test]
fn deep_expressions_elaborate_in_their_size() {
    for (growth, size) in [
        (Growth::LeftPlus, 10_000),
        (Growth::RightPlus, 10_000),
        (Growth::Lists, 1_000),
    ] {
        assert_eq!(elaborates(&grown(growth, size)), Ok(()), "{growth:?}");
    }
}

/// A witness is searched for as deep as the type it is asked at nests: at a structure of eight thousand levels, each level's premise asked of the one beneath, where the search once ran off the end of its stack. The type is computed, so what is deep is the search, and neither the text nor the type it is read off.
#[test]
fn a_witness_is_searched_for_as_deep_as_its_type_nests() {
    let source = r#"
        use /std/{Nat, print}
        concept Deep(A: Type): Type { depth: Nat }
        struct Z: Type { Nat }
        struct S(A: Type): Type { A }
        satisfy Deep(Z) { depth = 0 }
        satisfy (@A: Type, use Deep(A)) -> Deep(S(A)) { depth = Deep/depth(@A) + 1 }
        def up(n: Nat) -> Type => match n | 0 => Z | m + 1 => S(up(m)) end;
        print(Nat/to_str(Deep/depth(@up(8192))))
        "#;

    assert_eq!(elaborates(source), Ok(()));
}

/// Elaboration takes a scope in its size: a `let` chain of six thousand bindings, each operator minting its metavariables under every binding before it; an `Io` block of two thousand statements, each a frame over the last; a function summing a thousand parameters, and one claiming that sum in its codomain; two thousand nested lambdas; and a lambda summing two thousand bindings before it. A judgment reads its scope through the frames' persistent maps, and a metavariable is born over its scope's telescope and identity spine, shared, so none pays the binders above it; a close or a materialization passes over what it cannot change, so none pays the statements or the lambdas within it, a close of the summing lambda reads the spine entries that hold its binder, and a close of the codomain rewrites the spine its metavariables share once for all of them; and a node's free variables share its children's, so a sum naming one more binding a level pays for that one.
#[test]
fn a_wide_scope_elaborates_in_its_size() {
    for (growth, size) in [
        (Growth::LetPlus, 6_000),
        (Growth::Statements, 2_000),
        (Growth::ParametersSummed, 1_000),
        (Growth::CodomainSummed, 1_000),
        (Growth::Lambdas, 2_000),
        (Growth::LetsSummed, 2_000),
    ] {
        assert_eq!(elaborates(&grown(growth, size)), Ok(()), "{growth:?}");
    }
}

/// A family of four thousand constructors compiles in its size: each constructor is an item of its own, and each imports the one constructor it reads of the family's row, at its position, rather than the row.
#[test]
fn a_family_of_many_constructors_compiles_in_its_size() {
    assert_eq!(compiles(&grown(Growth::Constructors, 4_000)), Ok(()));
}

/// A chain of constant prints folds in its length, at a program's top level and in a function's body: each print's description is copied where it stands, its bytes reaching the host write as one constant, and the continuation each link names is that function rather than a copy carrying the rest of the chain into the next round, so twice the prints leave at most twice the writes in the optimized code.
#[test]
fn a_chain_of_constant_prints_folds_in_its_length() {
    let [top_level_8, top_level_16] =
        [8, 16].map(|size| host_writes(&anf_optm(&printed_lines(size))));
    let [in_body_8, in_body_16] =
        [8, 16].map(|size| host_writes(&anf_optm(&grown(Growth::Statements, size))));
    for (shape, shorter, longer) in [
        ("at the top level", &top_level_8, &top_level_16),
        ("in a function's body", &in_body_8, &in_body_16),
    ] {
        assert!(
            longer.len() <= 2 * shorter.len(),
            "{shape}, 16 prints leave {} host writes where 8 leave {}",
            longer.len(),
            shorter.len(),
        );
    }

    let constant = top_level_16.iter().flatten().collect::<Vec<_>>();
    for line in 1..=16 {
        let message = format!("line {line}\n").into_bytes();
        assert!(
            constant.contains(&&message),
            "line {line}'s bytes reach no host write as a constant"
        );
    }
}

/// A concept of two thousand methods compiles in its size: each method's wrapper reads its one field of the concept's record, its parameter's shape off the record's row, and the record type's sort alone, where each once read every field.
#[test]
fn a_concept_of_many_methods_compiles_in_its_size() {
    assert_eq!(compiles(&grown(Growth::Methods, 2_000)), Ok(()));
}

/// Two thousand lambdas applied in turn compile: each is moved into its one call as the one around it is, within one pass of the continuation optimizer's shrinker, where a round apiece would run the optimizer past its backstop.
#[test]
fn a_nest_of_lambdas_applied_in_turn_compiles_in_its_size() {
    assert_eq!(compiles(&grown(Growth::Lambdas, 2_000)), Ok(()));
}

/// A thousand matches, each on the `let` before it, compile: a local definition is read by value once, where it is made, its body stored with its solutions substituted, and a settlement is kept for as long as what it read stands, so no arm reads the chain before it again, and a probe under an arm is spelled once for its lookup, outside its metavariables' occurrences.
#[test]
fn a_chain_of_matches_each_on_the_let_before_it_compiles_in_its_size() {
    assert_eq!(compiles(&grown(Growth::ChainedMatches, 1_000)), Ok(()));
}

/// `pick(code)`, a match whose arms each discharge two bounds over what they return, as a table of a terminal's keys by their numbers does: `size` literal arms, and past them a catch-all guarded by a range the bounds of its own arm are proved from.
fn literal_arms(size: usize) -> String {
    let arms = (1..=size)
        .map(|k| fill!("    | ${k} => take(${k})\n", k))
        .collect::<String>();
    program(
        &fill!(
            "use /std/Bool/{Holds}\n\ndef take(n: Nat, @from: Holds(1 <= n), @to: Holds(n <= 1000)) -> Nat => n;\n\ndef pick(code: Nat) -> Nat =>\n    match code\n${arms}    | _, Nat/in_range(code, 100, 900) => take(code - 99)\n    | _ => 0\n    end;\n",
            arms,
        ),
        "pick(a)",
    )
}

/// A match settles each fact above its arms once, and reads a fact only where a form may meet it: forty literal arms and a guarded catch-all elaborate within a hundred and fifty thousand units, and forty guards each discharging two bounds within nine hundred and twenty thousand. A spelling is kept across a height whose equation answers none of the forms its reduction asked, and the shared rule is asked of a settled spelling, in a probe's scan and in that test alike, only where the form meets its threshold, so a form meets a catch-all's literals at a comparison each, where reading each cost a square in the arms, and settling each fact again at every arm's height a cube.
#[test]
fn a_match_settles_each_fact_above_its_arms_once() {
    assert_eq!(elaborates_within(&literal_arms(40), 150_000), Ok(()));
    assert_eq!(elaborates_within(&guard_chain(40), 920_000), Ok(()));
}

/// How many nodes each checker looks at as it checks `source`, the elaborator and then the certifier, the prelude's restore left out.
fn looks_checking(source: &str) -> [u64; 2] {
    let looked = |source: &str| {
        let entrypoint = source.parse::<Entrypoint>().expect("a growth parses");
        let before = looks();
        // A refusal is counted, never printed: its terms are the growth's whole graph, which a printout would walk as a tree.
        let Ok(checked) =
            typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        else {
            panic!("the growth is refused by the elaborator");
        };
        let elaborated = looks();
        let refusals = recheck_with_prelude(&checked.program, &Judging::default());
        let certified = looks();
        assert!(
            refusals.is_empty(),
            "the growth is refused by the certifier {} times",
            refusals.len()
        );

        [elaborated - before, certified - elaborated]
    };
    // The prelude is restored once a thread, and its restore is no part of the check.
    looked(&grown(Growth::Matches, 1));

    looked(source)
}

/// A match on many numerals, and matches nested in one another's arms, check in their size: twice as many are looked at fewer than two and a half times as often. The elaborator spelled every equation in force again for each it recorded, one a guard and one for each numeral a catch-all is past; and the certifier, recording each checked term by value before it knew the term's half, walked every nested match again at each depth.
#[test]
fn arms_and_matches_nested_in_them_check_in_their_size() {
    for (growth, size) in [(Growth::Arms, 400), (Growth::HeadlessMatches, 200)] {
        let fewer = looks_checking(&grown(growth, size));
        let more = looks_checking(&grown(growth, size * 2));
        for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
            .into_iter()
            .zip(fewer.into_iter().zip(more))
        {
            assert!(
                more * 2 < fewer * 5,
                "{checker} looked at {more} nodes of `{growth:?}` at {} and {fewer} at {size}",
                size * 2
            );
        }
    }
}

/// A block of `size` lines, each a pair of the line before it twice over, in a callback of an action whose monad nothing in it says: `Monad/pure(1)` ends the block, and the `!` that runs the action gives the monad.
fn tower_in_an_open_action(size: usize) -> String {
    let lines = (1..size)
        .map(|line| format!("let x{line} = (x{0}, x{0});\n", line - 1))
        .collect::<String>();

    fill!(
        r#"
        use /std/{Io, Nat, print}
        use /std/ops/{Monad}
        def run(@M: (Type) -> Type, @A: Type, body: () -> M(A)) -> M(A) => body();
        def go() -> Io({}) =>
            let n = run(() =>
                let x0 = (1, 1);
                ${lines}
                Monad/pure(1))!;
            print(Nat/to_str(n));
        go()
        "#,
        lines
    )
}

/// An action whose monad only its `!` gives is elaborated once: a block of sixteen lines, whose types double with each, is looked at fewer than four times as often as one of eight. Read again at the bind, each line's type would be read as the tree it is, a shared part once for each path to it.
#[test]
fn an_action_whose_monad_is_open_is_elaborated_once() {
    let [fewer, more] = [8, 16].map(|size| {
        let [elaborated, _] = looks_checking(&tower_in_an_open_action(size));

        elaborated
    });

    assert!(
        more < fewer * 4,
        "the elaborator looked at {more} nodes at 16 lines and {fewer} at 8"
    );
}

/// A block of `size` lines, each a pair of the line before it twice over, in an arm of an action whose type is stuck on what it matches: `Fam(n)` is an `Io(Nat)` in either arm and no action as it is written.
fn tower_in_a_stuck_action(size: usize) -> String {
    let lines = (1..size)
        .map(|line| format!("let x{line} = (x{0}, x{0});\n", line - 1))
        .collect::<String>();

    fill!(
        r#"
        use /std/{Io, Nat, print}
        def Fam(n: Nat) -> Type => match n | 0 => Io(Nat) | _ + 1 => Io(Nat) end;
        def act(n: Nat) -> Fam(n) => match n | 0 => Io/pure(1) | _ + 1 => Io/pure(2) end;
        def go(n: Nat) -> Io({}) =>
            let answered = match n
                | 0 =>
                    let x0 = (1, 1);
                    ${lines}
                    act(n)
                | _ + 1 => act(n)
                end!;
            print(Nat/to_str(answered));
        go(0)
        "#,
        lines
    )
}

/// An action whose type is stuck on what it matches is read again at its region's monad, in the size of what its elaboration built: a block of sixteen lines, whose types double with each, is looked at fewer than four times as often as one of eight, and answers what its arm does.
#[test]
fn an_action_whose_type_is_stuck_is_read_again_in_its_size() {
    let [fewer, more] = [8, 16].map(|size| {
        let [elaborated, _] = looks_checking(&tower_in_a_stuck_action(size));

        elaborated
    });

    assert!(
        more < fewer * 4,
        "the elaborator looked at {more} nodes at 16 lines and {fewer} at 8"
    );
    assert_eq!(run(&tower_in_a_stuck_action(8)), b"1");
}

/// A recursion of `size` functions and the one that calls each of them in turn, which they each call back.
fn dispatcher(size: usize) -> String {
    let calls = joined((0..size).map(|index| format!("g{index}(p)")), " + ");
    let called = (0..size)
        .map(|index| {
            format!("def g{index}(n: Nat) -> Nat => match n | 0 => {index} | p + 1 => f(p) end;\n")
        })
        .collect::<String>();
    program(
        &fill!(
            "def f(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => ${calls} end;\n${called}",
            calls,
            called
        ),
        "f(a)",
    )
}

/// A recursion closes over its members in their number: eight hundred functions one calls look at fewer than two and a half times what four hundred do, where each hole a body solved had every member rewritten in what it stands under.
#[test]
fn a_recursion_closes_in_the_number_of_its_members() {
    let fewer = looks_checking(&dispatcher(400));
    let more = looks_checking(&dispatcher(800));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            more * 2 < fewer * 5,
            "{checker} looked at {more} nodes of eight hundred members and {fewer} of four hundred"
        );
    }
}

/// What a spelling is kept by is no part of the spelling it was kept inside: a rule asked of eight fields, another match between each and the next, looks at fewer than twenty times what it does of four, where each guard's settlement recording what every test for keeping inside it asked tripled the work with each field.
#[test]
fn guards_with_a_match_between_each_check_in_a_power_of_their_number() {
    let fewer = looks_checking(&fields_checked_in_turn(4));
    let more = looks_checking(&fields_checked_in_turn(8));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            more < fewer * 20,
            "{checker} looked at {more} nodes of eight fields and {fewer} of four"
        );
    }
}

/// A structure of `size` numbers with its derived `Eql`, and `laws` written over it.
fn wide(size: usize, laws: &str) -> String {
    let fields = joined((0..size).map(|k| format!("f{k}: Nat")), ", ");
    fill!(
        "use /std/{Eq, Io, Nat}\nuse /std/ops/{Eql}\n\nstruct Wide: pub Type { ${fields} }\n\nsatisfy Eql(Wide) { .. }\n\n${laws}\nIo/pure(())\n",
        fields,
        laws
    )
}

/// That two values of a structure of `size` numbers are one, as a function of an equation for each field, each matched in turn.
fn fields_matched(size: usize) -> String {
    let equations = (0..size)
        .map(|k| fill!("    e${k}: Eq()(a.f${k}, b.f${k}),\n", k))
        .collect::<String>();
    let matches = (0..size)
        .map(|k| fill!("    let refl() = e${k};\n", k))
        .collect::<String>();
    fill!(
        "def _one(\n    a: Wide,\n    b: Wide,\n${equations}) -> Eq()(a, b) =>\n${matches}    Eq/refl();\n",
        equations,
        matches
    )
}

/// A derived equality's laws match their fields' equations and not the proofs of them, so deriving them for a structure of eight numbers, and of sixteen, looks at fewer than four times what matching as many equations does. A proof matched as it is written is reduced again at every match inside its own.
#[test]
fn derived_laws_are_checked_as_the_equations_they_match_are() {
    for size in [8, 16] {
        let matched = looks_checking(&wide(size, &fields_matched(size)));
        let derived = looks_checking(&wide(size, "satisfy Eql/Lawful(Wide) { .. }\n"));
        for (checker, (matched, derived)) in ["the elaborator", "the certifier"]
            .into_iter()
            .zip(matched.into_iter().zip(derived))
        {
            assert!(
                derived < matched * 4,
                "{checker} looked at {derived} nodes of the laws of {size} fields and {matched} of their equations matched"
            );
        }
    }
}

/// The laws of a structure's derived equality look at fewer than eight times as much each time its fields double, as those of a constructor of as many payloads do: each equation is matched between two variables. Between two field reads each would stand recorded, and be entered again in the arm of every one after it.
#[test]
fn derived_laws_are_checked_in_a_power_of_the_fields() {
    let laws = |size| looks_checking(&wide(size, "satisfy Eql/Lawful(Wide) { .. }\n"));
    let (fewer, more) = (laws(10), laws(20));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            more < fewer * 8,
            "{checker} looked at {fewer} nodes of the laws of 10 fields and {more} of those of 20"
        );
    }
}

/// `size` values lifted beside the one that gives the monad they are lifted into, which is written last.
fn lifted_beside_one(size: usize) -> String {
    let lifted = joined((0..size).map(|_| "Monad/lift(r())".to_string()), ", ");
    fill!(
        "use /std/{Io, List, Nat, Result, Str}\nuse /std/ops/{Monad}\n\ndef r() -> Result(Str, Nat) => Result/success(1);\ndef t() -> Io/Try(Str, Nat) => Io/Try/pure(1);\ndef all(@N: (Type) -> Type, _lifted: List(N(Nat)), _last: N(Nat)) -> Nat => 0;\npub def go() -> Nat => all([${lifted}], t());\n\nIo/pure(())\n",
        lifted
    )
}

/// What a hole is given is read off the conversions that may give it a type: a hundred and sixty values lifted beside the one that gives their monad look at fewer than two and a half times what eighty do, where each lift once reduced the pair every other had left on that monad's hole.
#[test]
fn values_lifted_beside_one_another_check_in_their_number() {
    let fewer = looks_checking(&lifted_beside_one(80));
    let more = looks_checking(&lifted_beside_one(160));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            more * 2 < fewer * 5,
            "{checker} looked at {more} nodes of a hundred and sixty lifts and {fewer} of eighty"
        );
    }
}

/// A family of `size` constructors, each holding a text `s` and a proof of `claim`, beside a claim `_fits` that reaches `Str/to_lower` and its case tables.
fn proofs_held(size: usize, claim: &str) -> String {
    let constructors = (0..size)
        .map(|k| fill!("| c${k}(s: Str, @fits: Holds(${claim}))\n", k, claim))
        .collect::<String>();
    fill!(
        "use /std/{Bool, Io, Str}\nuse /std/Bool/{Holds}\n\ndef _fits(s: Str) -> Bool => Bool/not(Str/contains(Str/to_lower(s), \"</x\"));\n\ninduct _Fitted: Type\n${constructors}end\n\nIo/pure(())\n",
        constructors
    )
}

/// What the declarations a payload names reach is read once for the family, not once a constructor: fifty-six constructors more, each holding a proof over `Str/to_lower`, add fewer than ten times the looks they add holding a proof that reaches nothing, in each checker.
#[test]
fn each_constructor_does_not_read_again_what_its_payload_reaches() {
    let added = |claim: &str| {
        // What the prelude says its declarations reach is read once a thread, and is no part of what a constructor adds.
        looks_checking(&proofs_held(1, claim));
        let fewer = looks_checking(&proofs_held(8, claim));
        let more = looks_checking(&proofs_held(64, claim));
        [more[0] - fewer[0], more[1] - fewer[1]]
    };
    let reaching = added("_fits(s)");
    let nothing = added("true");
    for (checker, (reaching, nothing)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(reaching.into_iter().zip(nothing))
    {
        assert!(
            reaching < nothing * 10,
            "{checker} looked at {reaching} nodes more where the payload reaches a table, and {nothing} where it reaches nothing"
        );
    }
}

/// `class(code)`, a classifier of `size` ranges with a gap between each two, each guard a range check and no arm discharging a bound.
fn range_guards(size: usize) -> String {
    let arms = (0..size)
        .map(|k| {
            let (low, high) = (10 * k, 10 * k + 8);
            fill!(
                "    | ${low} <= code && code <= ${high} => ${k}\n",
                low,
                high,
                k
            )
        })
        .collect::<String>();
    program(
        &fill!(
            "def class(code: Nat) -> Nat =>\n    match\n${arms}    | _ => ${size}\n    end;\n",
            arms,
            size,
        ),
        "class(a)",
    )
}

/// A premise of `size` calls of `drops`, each the second argument of the one around it, handed to a lemma whose own premise is those calls over its implicits. `drops` answers its second argument alone, so the two are one where `through`'s calls at the foot of them are, whatever its `firsts` and its `lasts` say, each as the lemma writes it and as it is used.
fn nested_premise(size: usize, firsts: [&str; 2], lasts: [&str; 2]) -> String {
    let [lemma, used] = [("through(f, e)", 0), ("through(g, c)", 1)].map(|(foot, side)| {
        (0..size).fold(foot.to_string(), |inner, _| {
            format!("drops({}, {inner}, {})", firsts[side], lasts[side])
        })
    });
    fill!(
        r#"
        use /std/{Bool, print}
        use /std/Bool/{Holds}
        def through(f: (Bool) -> Bool, e: Bool) -> Bool => f(f(e));
        def answers(b: Bool) -> Bool => b;
        def drops(_a: Bool, b: Bool, _d: Bool) -> Bool => answers(b);
        def lemma(@e: Bool, @f: (Bool) -> Bool, p: Holds(${lemma})) -> Bool => f(e);
        def used(g: (Bool) -> Bool, c: Bool, d: Bool, p: Holds(${used})) -> Bool => lemma(p);
        print("ok")
        "#,
        lemma,
        used,
    )
}

/// Two calls that did not agree are answered from what was remembered where they are met again spelled alike, so a premise whose calls differ in an argument they take no notice of gives a lemma its implicits off the foot of sixteen. The argument beside the nest waits or solves at once, and the last is refused as it is written or by what the nest has solved. Met with other of its metavariables solved, a call is spelled otherwise, and is asked again.
#[test]
fn two_calls_met_again_as_they_were_spelled_are_not_asked_again() {
    for (firsts, lasts) in [
        (["f(e)", "g(c)"], ["false", "true"]),
        (["e", "c"], ["false", "true"]),
        (["f(e)", "g(c)"], ["e", "d"]),
    ] {
        assert_eq!(
            elaborates(&nested_premise(16, firsts, lasts)),
            Ok(()),
            "{firsts:?}, {lasts:?}"
        );
    }
}

/// [`nested_premise`] where each call takes an implicit of its own, `@a0` and those after it, which the term at the foot names as well: what is solved around a call then says what the calls inside it are spelled with.
fn nested_premise_of_its_own_implicits(size: usize, lasts: [&str; 2]) -> String {
    let [lemma, used] = [
        ("a", "through(f, e)", lasts[0]),
        ("c", "through(g, c)", lasts[1]),
    ]
    .map(|(name, foot, last)| {
        let foot = (0..size).rev().fold(foot.to_string(), |inner, at| {
            format!("both({name}{at}, {inner})")
        });

        (0..size).rev().fold(foot, |inner, at| {
            format!("drops({name}{at}, {inner}, {last})")
        })
    });
    let implicits = (0..size)
        .map(|at| format!("@a{at}: Bool, "))
        .collect::<String>();
    let given = (0..size)
        .map(|at| format!("c{at}: Bool, "))
        .collect::<String>();
    fill!(
        r#"
        use /std/{Bool, print}
        use /std/Bool/{Holds}
        def through(f: (Bool) -> Bool, e: Bool) -> Bool => f(f(e));
        def both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;
        def answers(b: Bool) -> Bool => b;
        def drops(_a: Bool, b: Bool, _d: Bool) -> Bool => answers(b);
        def lemma(@f: (Bool) -> Bool, @e: Bool, ${implicits}p: Holds(${lemma})) -> Bool => f(e);
        def used(g: (Bool) -> Bool, c: Bool, ${given}p: Holds(${used})) -> Bool => lemma(p);
        print("ok")
        "#,
        implicits,
        lemma,
        given,
        used,
    )
}

/// Two calls that hold two literals in one place are two before any argument beside them is asked, so a premise of twelve calls, each with an implicit of its own beside the nest, gives a lemma its implicits within the budget. Asked after the nest, the literals are refused again for each way the nest is solved.
#[test]
fn two_calls_two_literals_tell_apart_do_not_ask_the_open_ones() {
    assert_eq!(
        elaborates(&nested_premise_of_its_own_implicits(12, ["false", "true"])),
        Ok(())
    );
}

/// Two arguments with nothing left to solve that were refused once end the asking of any call that holds them, so a premise of twelve calls, each with an implicit of its own beside the nest and a last argument that computes to another literal, gives a lemma its implicits within the budget. Asked in its place after the nest, the pair is reached again for each way the nest is solved, and ten calls spend the budget.
#[test]
fn two_settled_arguments_refused_once_do_not_ask_the_open_ones_again() {
    assert_eq!(
        elaborates(&nested_premise_of_its_own_implicits(
            12,
            ["answers(false)", "answers(true)"]
        )),
        Ok(())
    );
}

/// A guard's operators put nothing to the guards above it: a classifier of a hundred and sixty ranges, whose arms claim nothing, elaborates within a hundred thousand units. Each `<=` and `&&` resolves its witness at a goal that names no local once its metavariable is read, which no guard's equation says anything of.
#[test]
fn a_guards_operators_put_nothing_to_the_guards_above_it() {
    assert_eq!(elaborates_within(&range_guards(160), 100_000), Ok(()));
}

/// How many nodes the elaborator looks at over `source`, accepted or refused, where a declaration may spend three million units, and a guard as much at its last reading.
fn looks_elaborating(source: &str) -> u64 {
    // The prelude is restored once a thread, and its restore is no part of the count.
    assert_eq!(elaborates(&grown(Growth::Matches, 1)), Ok(()));
    let before = looks();
    let _verdict = elaborates_within(source, 3_000_000);

    looks() - before
}

/// `size` calls nested in one another, each the pair of what it is handed twice over, around a numeral, which waits for its type until the whole is read: at a program's top level, and under a parameter, which the metavariables left open there are born over.
fn nested_pairs(size: usize) -> String {
    let pairs = format!("{}1{}", "two(".repeat(size), ")".repeat(size));

    fill!(
        r#"
        use /std/{Nat, print}
        def two(@A: Type, a: A) -> {A, A} => (a, a);
        def drop(@A: Type, _a: A) -> Nat => 0;
        def under(n: Nat) -> Nat => drop(${pairs}) + n;
        print(Nat/to_str(drop(${pairs}) + under(1)))
        "#,
        pairs,
    )
}

/// Calls nested in one another are elaborated in their graph where the type of each holds that of the one inside it twice and the innermost waits for its own: twice as many are looked at fewer than eight times as often, where a reading of the types as their trees looks sixty-four times as often. Each type found on the way out is a solution checked, over one metavariable that stays open to the end.
#[test]
fn calls_nested_around_what_waits_for_its_type_elaborate_in_their_graph() {
    let [fewer, more] = [6, 12].map(|size| {
        let source = nested_pairs(size);
        assert_eq!(elaborates(&source), Ok(()), "{size} calls");

        looks_elaborating(&source)
    });

    assert!(
        more < fewer * 8,
        "twelve calls are looked at {more} times and six {fewer}"
    );
}

/// `f`, whose arm on `slow(1000000000) + x <= 3` holds `lines` and answers `answer`: a guard that says nothing of what they claim, and never ends.
fn under_an_endless_guard(lines: &str, answer: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, List, print}
        use /std/Bool/{Holds}
        def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
        def need(n: Nat, m: Nat, @_p: Holds(n <= m)) -> Nat => n;
        def f(x: Nat, y: Nat, _q: Holds(y <= 50)) -> Nat =>
            match slow(1000000000) + x <= 3
            | true =>
                ${lines}
                ${answer}
            | false => 0
            end;
        print("ok")
        "#,
        lines,
        answer
    )
}

/// A guard that never ends is read as far once for all the bounds in its scope, however many they are and however often one is asked: eight bounds that a hypothesis proves cost less than twice what two do, and so does a bound nothing proves, asked again as each of eight lists beside it is given its type.
#[test]
fn an_endless_guard_is_paid_for_once_by_all_the_bounds_in_its_scope() {
    let many_bounds = |size: usize| {
        let lines = (0..size)
            .map(|k| format!("let r{k} = need(y, {});\n", 100 + k))
            .collect::<String>();

        under_an_endless_guard(&lines, &joined((0..size).map(|k| format!("r{k}")), " + "))
    };
    let one_bound_asked_often = |size: usize| {
        let open = (0..size)
            .map(|k| format!("let a{k} = [];\n"))
            .collect::<String>();
        let given = (0..size)
            .map(|k| format!("let b{k} = [..a{k}, y];\n"))
            .collect::<String>();
        let lengths = joined((0..size).map(|k| format!("List/length(b{k})")), " + ");

        under_an_endless_guard(
            &format!("{open}let r = need(y, 10);\n{given}"),
            &format!("r + {lengths}"),
        )
    };

    assert_eq!(elaborates_within(&many_bounds(2), 3_000_000), Ok(()));
    let refused =
        elaborates_within(&one_bound_asked_often(2), 3_000_000).expect_err("no fact proves it");
    assert!(refused.contains("Bound"), "{refused}");
    for source in [
        &many_bounds as &dyn Fn(usize) -> String,
        &one_bound_asked_often,
    ] {
        let [two, eight] = [2, 8].map(|size| looks_elaborating(&source(size)));

        assert!(eight < two * 2, "{two} for two, {eight} for eight");
    }
}

/// A refusal in an arm whose guard never ends is told for as much on any budget: that the facts of the arm rule it out is a line beside the refusal, and the guard is computed no further for it on more.
#[test]
fn a_refusal_under_an_endless_guard_costs_the_same_on_any_budget() {
    let source = under_an_endless_guard("", "\"x\"");
    // The prelude is restored once a thread, and its restore is no part of the count.
    assert_eq!(elaborates(&grown(Growth::Matches, 1)), Ok(()));
    let [less, more] = [1_000_000, 10_000_000].map(|budget| {
        let before = looks();
        let refused = elaborates_within(&source, budget).expect_err("a text is no number");
        let looked = looks() - before;
        assert!(refused.contains("TypeMismatch"), "{refused}");

        looked
    });

    assert!(more < less * 2, "{less} on a million units, {more} on ten");
}

/// Ten thousand one hundred `+` in one function are emitted as a module the engine validates, written in one expression and as a `let` chain: each operator's value dies where the next is written, so the emitter folds their locals by liveness onto a few, where a local apiece would pass the engine's fifty thousand.
#[test]
fn ten_thousand_operators_in_one_function_fit_the_engine_s_locals() {
    for growth in [Growth::LeftPlus, Growth::LetPlus] {
        assert_eq!(emits(&grown(growth, 10_100)), Ok(()), "{growth:?}");
    }
}

/// A `match` holds an arm's constant in that arm alone: one of four hundred arms is emitted with the locals of one of ten, where constants bound ahead of the branch are all held across it, a local for each arm, and pass the engines' fifty thousand at as many arms.
#[test]
fn a_match_holds_an_arm_s_constant_in_that_arm_alone() {
    let choosing = |count: usize| {
        let arms = joined(
            (0..count).map(|arm| format!("| {arm} => {}", arm * 7 + 3)),
            " ",
        );
        program(
            &fill!(
                "def f(n: Nat) -> Nat => match n ${arms} | _ => 1 end;\n",
                arms
            ),
            "f(a + 9)",
        )
    };

    assert_eq!(most_locals(&choosing(400)), most_locals(&choosing(10)));
    assert_eq!(run(&choosing(10)), b"66\n");
    assert_eq!(run(&choosing(400)), b"66\n");
}

/// A literal of ten thousand and one elements is emitted as a module every engine takes: a list of constants and a list of computed values, each an array made at its length and stored an element at a time, where one instruction makes an array of ten thousand at the most.
#[test]
fn a_literal_past_ten_thousand_elements_is_emitted_inside_the_engines_limits() {
    const LENGTH: usize = 10_001;

    let constants = joined((0..LENGTH).map(|at| at.to_string()), ", ");
    let computed = joined((0..LENGTH).map(|at| format!("n + {at}")), ", ");

    for elements in [constants, computed] {
        let source = program(
            &fill!(
                "def f(n: Nat) -> Nat =>\n    let literal: /std/List(Nat) = [${elements}];\n    /std/Option/unwrap_or(/std/List/try_get(literal, n), 7);\n",
                elements,
            ),
            "f(a)",
        );
        assert_eq!(emits(&source), Ok(()));
    }
}

/// A top-level `Bytes` of ten thousand and one computed elements, which the optimizer's evaluator forces an append a level, is stopped by the evaluator's cap, `MAX_CALL_DEPTH` (`curios-anf/src/optimize/evaluate/budget.rs`), as a call that waits is, and computed as the program runs, where it once ended the compiler's stack.
#[test]
fn a_top_level_literal_of_computed_elements_past_the_evaluator_s_cap_compiles() {
    const LENGTH: usize = 10_001;

    let elements = repeated("id(0)", LENGTH, ", ");
    let source = program(
        &fill!(
            "def id(b: /std/Byte) -> /std/Byte => b;\n\ndef bytes: /std/Bytes = 0x[${elements}];\n",
            elements,
        ),
        "/std/Bytes/length(bytes)",
    );
    assert_eq!(run(&source), b"10001\n");
}

/// A module's constants share one data segment, however many a program writes, where an engine takes a hundred thousand: texts, `Bytes` and wide numbers of either sign are each read back whole from where they lie in it.
#[test]
fn constants_share_one_data_segment_and_read_back_whole() {
    let source = r#"
use /std/{Nat, Str}

def natural(n: Nat) -> Nat => match n | 0 => 123456789012345678901234567890 | 1 => 99999999999999999999 | _ => 7 end;
def integer(n: Nat) -> /std/Int => match n | 0 => -123456789012345678901234567890 | _ => -99999999999999999999 end;
def bytes(n: Nat) -> /std/Bytes => match n | 0 => 0x[1, 2, 3, 4, 5, 6, 7] | 1 => 0x[9, 8, 7, 6, 5, 4] | _ => 0x[] end;
def digits(b: /std/Bytes) -> Nat => /std/Bytes/fold(b, 0, (x, s) => s * 10 + /std/Byte/to_nat(x));
def text(n: Nat) -> Str => match n | 0 => "the first text" | _ => "and then the second" end;
def line(n: Nat) -> Str => Str/join([Nat/to_str(natural(n)), /std/Int/to_str(integer(n)), Nat/to_str(digits(bytes(n))), text(n)], ", ");

def entry() -> /std/Io({}) =>
    let a = /std/List/length(/std/Proc/args()!);
    /std/print(Str/concat(Str/join([line(a), line(a + 1)], "; "), "\n"));

entry()
"#;

    assert_eq!(
        String::from_utf8_lossy(&run(source)),
        "123456789012345678901234567890, -123456789012345678901234567890, 1234567, the first text; 99999999999999999999, -99999999999999999999, 987654, and then the second\n"
    );

    let text = emitted_text(source);
    assert_eq!(text.matches("(data $constants ").count(), 1);
    assert_eq!(
        text.matches("(data ").count(),
        1 + text.matches("(data $refusal/").count(),
        "only the constants and the refusals hold data"
    );
}

/// A function's locals grow with what it binds: a chain of calls whose answers are all kept to the end is emitted with locals in its length, each value in the one local the function holds it in, where a block binding again every value live into it bound the chain's whole live set at each call.
#[test]
fn a_chain_of_calls_whose_answers_are_all_kept_is_emitted_with_locals_in_its_length() {
    let (hundred, two_hundred) = (most_locals(&kept_calls(100)), most_locals(&kept_calls(200)));

    assert!(
        two_hundred < 3 * hundred,
        "two hundred calls hold {two_hundred} locals, a hundred {hundred}"
    );
}

/// A structure of 10 001 fields and a family whose constructor carries 10 001 run, and a tuple of 10 001 elements handed to a function is emitted as a module the engine validates: a struct type past the engine's 10 000 fields keeps 9 999 and nests the rest in a trailing struct.
#[test]
fn a_struct_past_the_engine_s_fields_spills_into_a_trailing_struct() {
    let width = 10_001;
    let values = joined((0..width).map(|index| format!("a + {index}")), ", ");

    let fields = joined((0..width).map(|index| format!("x{index}: Nat")), ", ");
    let named = joined(
        (0..width).map(|index| format!("x{index} = a + {index}")),
        ", ",
    );
    let last = width - 1;
    let structure = program(
        &fill!(
            "struct Wide: Type { ${fields} }\n\ndef f(a: Nat) -> Nat =>\n    let w = Wide { ${named} };\n    w.x${last};\n",
            fields,
            named,
            last,
        ),
        "f(a)",
    );
    assert_eq!(run(&structure), b"10000\n");

    let payload = repeated("Nat", width, ", ");
    let binders = joined((0..width).map(|index| format!("x{index}")), ", ");
    let constructor = program(
        &fill!(
            "induct Wide: Type\n| make(${payload})\nend\n\ndef f(a: Nat) -> Nat => match Wide/make(${values}) | make(${binders}) => x${last} end;\n",
            payload,
            values,
            binders,
            last,
        ),
        "f(a)",
    );
    assert_eq!(run(&constructor), b"10000\n");

    let wide = repeated("Nat", width, ", ");
    let tuple = program(
        &fill!(
            "def pick(n: Nat, t: {${wide}}) -> Nat => match n | 0 => t.${last} | _ => pick(n - 1, t) end;\n\ndef f(a: Nat) -> Nat =>\n    let t = (${values});\n    pick(a, t) + pick(a + 1, t);\n",
            wide,
            last,
            values,
        ),
        "f(a)",
    );
    assert_eq!(emits(&tuple), Ok(()));
}

/// A closure capturing 10 001 values, called where it is not known, is emitted as a module the engine validates: its environment is a struct past the engine's fields, spilled as any other.
#[test]
fn a_closure_capturing_past_the_engine_s_fields_spills_its_environment() {
    let width = 10_001;
    let lets = (0..width)
        .map(|index| format!("    let x{index} = a + {index};\n"))
        .collect::<String>();
    let captured = joined((0..width).map(|index| format!("x{index}")), " + ");
    let source = program(
        &fill!(
            "use /std/{List}\n\ndef apply(gs: List((Nat) -> Nat), n: Nat) -> Nat => match gs | [g, .._] => g(n) | [] => n end;\n\ndef f(a: Nat) -> Nat =>\n${lets}    apply([(n: Nat) => n + ${captured}, (n: Nat) => n], a);\n",
            lets,
            captured,
        ),
        "f(a)",
    );
    assert_eq!(emits(&source), Ok(()));
}

/// Closures of a hundred and one arities, each called where it is not known, run, as those of ninety-nine do: a module has a table for each arity, and an engine takes ten thousand.
#[test]
fn closures_of_a_hundred_and_one_arities_run() {
    let calling = |arities: usize| {
        let calls = (1..=arities).map(|arity| {
            let arrow = repeated("Nat", arity, ", ");
            let params = joined((0..arity).map(|index| format!("x{index}: Nat")), ", ");
            let args = repeated("n", arity, ", ");
            fill!(
                "def call${arity}(gs: /std/List((${arrow}) -> Nat), n: Nat) -> Nat =>\n    match /std/List/try_get(gs, n % 2) | some(g) => g(${args}) | none() => 0 end;\ndef pick${arity}(n: Nat) -> Nat => call${arity}([(${params}) => x0 + 1, (${params}) => x0 + 2], n);\n",
                arity,
                arrow,
                params,
                args,
            )
        });
        let total = joined((1..=arities).map(|arity| format!("pick{arity}(a)")), " + ");

        program(&calls.collect::<String>(), &total)
    };

    for arities in [99, 100, 101] {
        assert_eq!(run(&calling(arities)), format!("{arities}\n").into_bytes());
    }
}

/// A closure of 1 001 parameters, called where it is not known, runs, and a function returning a tuple of 1 001 elements its callers read is emitted as a module the engine validates: a signature past the engine's 1 000 parameters or results keeps 999 and passes the rest as one struct.
#[test]
fn a_signature_past_the_engine_s_parameters_or_results_spills_into_a_struct() {
    let width = 1_001;
    let last = width - 1;
    let arrow = repeated("Nat", width, ", ");
    let typed = joined((0..width).map(|index| format!("x{index}: Nat")), ", ");
    let arguments = joined((0..width).map(|index| format!("n + {index}")), ", ");
    let parameters = program(
        &fill!(
            "use /std/{List}\n\ndef apply(gs: List((${arrow}) -> Nat), n: Nat) -> Nat => match gs | [g, .._] => g(${arguments}) | [] => n end;\n\ndef f(a: Nat) -> Nat => apply([(${typed}) => x0 + x${last}, (${typed}) => x1], a);\n",
            arrow,
            arguments,
            typed,
            last,
        ),
        "f(a)",
    );
    assert_eq!(run(&parameters), b"1000\n");

    let elements = joined((0..width).map(|index| format!("a + {index}")), ", ");
    let results = program(
        &fill!(
            "def g(n: Nat, a: Nat) -> {${arrow}} => match n | 0 => (${elements}) | _ => g(n - 1, a + 1) end;\n\ndef f(a: Nat) -> Nat => g(a, a).${last} + g(a + 1, a).0;\n",
            arrow,
            elements,
            last,
        ),
        "f(a)",
    );
    assert_eq!(emits(&results), Ok(()));
}

/// Two thousand lambdas applied in turn at two calls compile: the nest is collapsed into one function of all its parameters, which both calls pass, where absorbing a level a round would run the optimizer past its backstop.
#[test]
fn a_nest_of_lambdas_applied_in_turn_at_two_calls_compiles_in_its_size() {
    let size = 2_000;
    let lambdas = (0..size)
        .map(|index| format!("(x{index}) => "))
        .collect::<String>();
    let applied = format!("g{}", "(a)".repeat(size));
    let source = program(
        &format!("def g: {}Nat = {lambdas}x0;\n", "(Nat) -> ".repeat(size)),
        &format!("{applied} + {applied}"),
    );
    assert_eq!(compiles(&source), Ok(()));
}

/// What each checker may spend on one declaration of a chain of recursive definitions sixteen links long: twice what the longest link's comparison costs the certifier, so each link is read once, where read on every path to it the budget runs out within the chain's first six links.
const CHAIN_BUDGET: u64 = 400_000;

/// Both checkers take a chain of recursive definitions in its length: sixteen families, each holding the one before it and spelt by its derived `Spell` witness, and sixteen functions, each spelling through `Spell/call` and calling the one before it by name, each chain's last link compared through a definition that spells as it does. The comparison decides two instances of each link's spelling by what its unfolding holds, and a link's spelling holds the one before it in `List/balanced`'s group, so forcing it reaches the previous link's member call: kept where its unfolding re-sticks, it is read once, by its group, where unfolded it would be read again on every path to it, twice a link.
#[test]
fn a_chain_of_recursive_definitions_is_checked_in_its_length() {
    for growth in [Growth::WitnessChain, Growth::FunctionChain] {
        let entrypoint = grown(growth, 16)
            .parse::<Entrypoint>()
            .expect("a growth parses");
        // A refusal is named and counted, never printed: its terms are a chain's whole graph, which a printout would walk as a tree.
        let Ok(checked) = typecheck_with_prelude(
            &Judging {
                budget: CHAIN_BUDGET,
                ..Judging::default()
            },
            &entrypoint,
            &RootSource::none(),
        ) else {
            panic!("{growth:?} is refused by the elaborator");
        };
        let refusals = recheck_with_prelude(
            &checked.program,
            &Judging {
                budget: CHAIN_BUDGET,
                ..Judging::default()
            },
        );

        assert!(
            refusals.is_empty(),
            "{growth:?} is refused by the certifier {} times",
            refusals.len()
        );
    }
}

/// The claim that a sum turned round is itself, `prove()`d, where its two halves are one recursion nested `size` deep over two variables: what the search asks of the two is whether they are one number, and they part at the foot alone.
fn sum_of_two_nestings(size: usize) -> String {
    let [left, right] =
        ["n", "m"].map(|foot| (0..size).fold(foot.to_string(), |inner, _| format!("f({inner})")));
    fill!(
        r#"
        use /std/{Nat, Eq, prove, print}
        def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => f(k) + 2 end;
        def turned(n: Nat, m: Nat, j: Nat) -> Eq()((${left} + ${right}) + j, j + (${left} + ${right})) => prove();
        print("ok")
        "#,
        left,
        right,
    )
}

/// Two nestings of one recursion are told apart in a power of their depth, each level's arguments compared once: unremembered, each would double what the levels beneath it cost.
#[test]
fn two_nestings_of_one_recursion_are_told_apart_in_a_power_of_their_depth() {
    let [once, twice] = [8, 16].map(|size| {
        let source = sum_of_two_nestings(size);
        assert_eq!(elaborates(&source), Ok(()), "{size} deep");
        looks_elaborating(&source)
    });
    assert!(twice < 8 * once, "{once} looks at 8 deep, {twice} at 16");
}

/// Every growth is a program at a small size, taken to a module the engine validates: what `growth_slopes` measures is a program, and one a stage refuses measures nothing. What Binaryen and Cranelift make of it is that measurement's to meet.
#[test]
fn every_growth_is_a_program_at_its_smallest() {
    for growth in Growth::ALL {
        assert_eq!(emits(&grown(growth, 3)), Ok(()), "{growth:?}");
    }
}

/// Lambdas applied in place, each in the argument of the next eighteen deep, are checked in their depth: the termination walk reads an argument where it is applied and passes over each copy of it in the body, as it passes over a `let`'s value in its tail. Read again at every copy, such a nest was read in the power of its depth, half a minute at fourteen.
#[test]
fn a_nest_of_applied_lambdas_is_checked_in_its_depth() {
    let nested = (0..18).fold(String::from("f(n)"), |inner, _| {
        format!("((x: Nat) => x + x)({inner})")
    });
    let source = format!(
        "use /std/{{Nat}}\n\ndef subject(f: (Nat) -> Nat, n: Nat) -> Nat => {nested};\n\n/std/print(\"read\")\n"
    );

    assert_eq!(compiles(&source), Ok(()));
}

/// Each element of a literal stands at every place it is written, whatever binds it: one written twice, one from outside the literal's region, one two literals hold, and one read again after the literal.
#[test]
fn a_literal_holds_each_element_where_it_is_written() {
    assert_eq!(
        run(r#"
            use /std/{List, Nat, Option, Proc, print}
            def at(xs: List(Nat), i: Nat) -> Nat => Option/unwrap_or(List/try_get(xs, i), 1000);
            def entry() -> /std/Io({}) =>
                let arguments = Proc/args()!;
                let k = List/length(arguments);
                let a = k + 3;
                let b = a * 5;
                let xs = [a, k, b, a, 7];
                let ys = [b, a + 1];
                let matched = at(xs, 0) == a && at(xs, 1) == k && at(xs, 2) == a * 5
                    && at(xs, 3) == a && at(xs, 4) == 7 && at(ys, 0) == b && at(ys, 1) == a + 1;
                print(match matched | true => "ok" | false => "no" end);
            entry()
            "#),
        b"ok"
    );
}

/// A literal holds its own elements wherever it stands: inside another, beside others that hold an element of it, in the arm of a branch over values bound ahead of it, and in a loop, where each turn makes its own; and a run of bytes as a list does.
#[test]
fn a_literal_inside_a_literal_an_arm_or_a_loop_holds_its_own_elements() {
    assert_eq!(
        run(r#"
            use /std/{Byte, Bytes, List, Nat, Option, Proc, print}
            def at(xs: List(Nat), i: Nat) -> Nat => Option/unwrap_or(List/try_get(xs, i), 1000);
            def row(rows: List(List(Nat)), i: Nat) -> List(Nat) =>
                Option/unwrap_or(List/try_get(rows, i), []);
            def byte_at(b: Bytes, i: Nat) -> Nat =>
                match Bytes/try_get(b, i) | some(x) => Byte/to_nat(x) | none() => 1000 end;
            def turns(n: Nat, k: Nat, rows: List(List(Nat))) -> List(List(Nat)) =>
                match n
                | 0 => rows
                | m + 1 => turns(m, k, [..rows, [m * 2 + k, k, m + k]])
                end;
            def entry() -> /std/Io({}) =>
                let arguments = Proc/args()!;
                let k = List/length(arguments);
                let a = k + 3;
                let nested = [[a, k + 1], [k + 2, a], [a, a]];
                let chosen = match k | 0 => [a, k + 7, a * 2, 9] | _ => [9, a] end;
                let second = match k | 0 => k + 7 | _ => a end;
                let turned = turns(3, k, []);
                let bytes = 0x[Byte/low(k + 65), Byte/low(a), 0x42, Byte/low(k + 65), Byte/low(a + 1)];
                let in_literals = at(row(nested, 0), 0) == a && at(row(nested, 0), 1) == k + 1
                    && at(row(nested, 1), 0) == k + 2 && at(row(nested, 1), 1) == a
                    && at(row(nested, 2), 0) == a && at(row(nested, 2), 1) == a;
                let in_an_arm = at(chosen, 1) == second;
                let in_a_loop = at(row(turned, 0), 0) == k + 4 && at(row(turned, 1), 0) == k + 2
                    && at(row(turned, 1), 2) == k + 1 && at(row(turned, 2), 0) == k;
                let in_bytes = Bytes/length(bytes) == 5 && byte_at(bytes, 0) == k + 65
                    && byte_at(bytes, 1) == a && byte_at(bytes, 2) == 66
                    && byte_at(bytes, 3) == k + 65 && byte_at(bytes, 4) == a + 1;
                let matched = in_literals && in_an_arm && in_a_loop && in_bytes;
                print(match matched | true => "ok" | false => "no" end);
            entry()
            "#),
        b"ok"
    );
}

/// The certifier takes a chain of alternatives in its length: what is left of it is named at each, where written out in the last it would name every case around it, and be walked again at each binder on the way.
#[test]
fn a_chain_of_alternatives_is_certified_in_its_length() {
    let chain = |count: usize| {
        let held = (0..count)
            .map(|at| fill!("x == ${at}", at))
            .collect::<Vec<_>>()
            .join(" || ");
        fill!(
            "use /std/{Nat, prove}\nuse /std/Bool/{Holds}\n\ndef f(x: Nat, held: Holds(${held})) -> Holds(x < ${count}) => prove();\n\n/std/print(\"\")\n",
            held,
            count
        )
    };
    let [[_, fewer], [_, more]] = [128, 256].map(|count| looks_checking(&chain(count)));

    assert!(
        more * 20 < fewer * 41,
        "the certifier looked at {more} nodes at 256 alternatives and {fewer} at 128"
    );
}

/// The certifier takes a chain of matches on an indexed family in its length, whether the family has one case or two: what an arm solves is an index of its scrutinee's type, typed with that type, where typing it again would walk the chain before it once more in every arm.
#[test]
fn a_chain_of_matches_on_an_indexed_family_is_certified_in_its_length() {
    for (cases, arms) in [
        ("| read(n: Nat, value: Nat): (n)", "| read(_, v) => v"),
        (
            "| read(n: Nat, value: Nat): (n) | done(n: Nat): (n)",
            "| read(_, v) => v | done(n) => n",
        ),
    ] {
        let chain = |count: usize| {
            let steps = (0..count)
                .map(|at| {
                    let next = at + 1;
                    fill!(
                        "    let x${next} = match b(x${at}) ${arms} end;\n",
                        next,
                        at,
                        arms
                    )
                })
                .collect::<String>();
            fill!(
                "use /std/{Nat}\n\ninduct Read: (Nat) -> Type ${cases} end\n\ndef f(b: (n: Nat) -> Read(n), x0: Nat) -> Nat =>\n${steps}    x${count};\n\n/std/print(\"\")\n",
                cases,
                steps,
                count
            )
        };
        let [[_, fewer], [_, more]] = [8, 16].map(|count| looks_checking(&chain(count)));

        assert!(
            more < fewer * 5,
            "the certifier looked at {more} nodes at 16 matches and {fewer} at 8, over {cases}"
        );
    }
}

/// A guard is kept past another by reading the one an arm adds, and no other in view: twice the guards are looked at fewer than three times as often, where each read again beside every other took more than four.
#[test]
fn a_guard_is_kept_past_another_with_no_other_read() {
    let [fewer, more] = [40, 80].map(|size| looks_checking(&guard_chain(size)));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            more < fewer * 3,
            "{checker} looked at {more} nodes of eighty guards and {fewer} of forty"
        );
    }
}
