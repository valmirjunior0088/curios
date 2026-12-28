//! What hoists to an interned global and what stays inline.

use {
    crate::{
        EmissionBody, EmissionData, EmissionModule, EmissionTail, EmissionValue, build,
        hoist_consts, structurize, test_support::*, value_id, value_name,
    },
    std::collections::{BTreeMap, BTreeSet},
};

#[test]
fn constant_tuples_hoist_to_one_interned_global() {
    let wat = wat(&constant_tuple_pair());
    // One construction in the start function serves both bindings; the projection reads it back through the const global.
    assert_eq!(count(&wat, "struct.new $tuple/1"), 1);
    assert_contains(&wat, "global.set $const/");
    assert_contains(&wat, "global.get $const/");
}

#[test]
fn runtime_tuples_stay_inline() {
    let wat = wat(&runtime_tuple());
    assert_contains(&wat, "struct.new $tuple/1");
    assert_absent(&wat, "const/");
}

#[test]
fn constant_bytes_literals_hoist_into_a_start_initialized_global() {
    let wat = wat(&bytes_len());
    assert_contains(&wat, "global.set $const/");
    assert_contains(&wat, "global.get $const/");
    // The program's one constant; a refusal's sentence is built by its helper from a `refusal/…` segment and is not counted here.
    assert_eq!(count(&wat, "array.new_data $bytes $constants"), 1);
}

/// A scalar past the i31 allocates its magnitude, so it hoists as a `Flt` does, and its limbs come from a data segment the start function reads — which is also where the aggregate over it is built.
#[test]
fn big_scalars_and_their_aggregates_hoist_into_start_initialized_globals() {
    let wat = wat(&big_tuple());
    assert_contains(&wat, "array.new_data $words $constants");
    assert_contains(&wat, "struct.new $big");
    assert_contains(&wat, "global.set $const/");
    assert_eq!(refusals_besides_the_exit(&wat), 0);
}

/// Every binding hoisting interns is constant data as `curios_cps::Module::constant_data` states it: the values a rebuild in place never writes into, since one interned global serves every use of an equal constant. A name the emitter mints is held to it as well: it is a literal's or a closure's, and no list, tuple or row.
#[test]
fn every_hoisted_binding_is_constant_data() {
    // Each module beside how many of its own values hoist.
    for (module, constants) in [
        (constant_tuple_pair(), 2),
        (runtime_tuple(), 0),
        (tuple_project(), 1),
        (bytes_len(), 1),
        (list_len(), 1),
        (big_tuple(), 1),
        (constant_row(), 2),
    ] {
        let representation = curios_cps::representation(&module);
        let mut structured = structurize(&build(
            &module,
            &representation.results,
            module.entry_suspension(),
        ));
        let mut hoisted = bound(&mut structured);
        hoist_consts(&mut structured);
        let left = bound(&mut structured);
        hoisted.retain(|name, _| !left.contains_key(name));
        let named = |values: &mut dyn Iterator<Item = curios_cps::ValueId>| {
            values
                .map(|value| value_name(value_id(value)).as_string())
                .collect::<BTreeSet<_>>()
        };
        let constant = named(&mut module.constant_data().into_iter());
        let values = named(&mut module.value_ids());
        let stray = hoisted
            .iter()
            .filter(|(name, built)| {
                (**built || values.contains(*name)) && !constant.contains(*name)
            })
            .collect::<Vec<_>>();
        assert!(
            stray.is_empty(),
            "{stray:?} hoisted beside constant data {constant:?}"
        );
        assert_eq!(
            hoisted.keys().filter(|name| values.contains(*name)).count(),
            constants,
            "{hoisted:?}"
        );
    }
}

/// A block takes its own parameters and no other: one that reads a value bound before it reads it where the function holds it, so a jump into it hands nothing for that value, and hoisting the value leaves the block and its edges as they stand.
#[test]
fn a_block_takes_no_parameter_for_a_binding_it_reads() {
    let module = constant_tuple_across_a_jump();
    let representation = curios_cps::representation(&module);
    let mut structured = structurize(&build(
        &module,
        &representation.results,
        module.entry_suspension(),
    ));
    assert_eq!(parameters(&mut structured), (0, 0));
    hoist_consts(&mut structured);
    assert_eq!(parameters(&mut structured), (0, 0));
    // The read still emits, off the global the binding was hoisted into.
    assert_contains(&wat(&module), "global.get $const/");
}

/// A function reading constant data binds it again at its entry, where hoisting reads it from its global, rather than taking it in at every call: `reader` takes nothing for the tuple over a number. A constant holding the closure of a function that reads a computed value is no such data, since built at every entry it would allocate where handing it in does not, so `reader` takes that one in.
#[test]
fn a_function_reading_constant_data_takes_in_only_what_holds_a_closure_over_a_computed_value() {
    let wat = wat(&constants_read_by_a_function());
    assert_eq!(params_of(&wat, "reader"), 1, "{wat}");
    assert_contains(&wat, "global.get $const/");
}

/// How many parameters the function whose emitted name ends in `hint` takes, read off the line after its header, where an unbounded rendering lists them all.
fn params_of(wat: &str, hint: &str) -> usize {
    let header = format!("${hint} (type ");
    let start = wat
        .find(&header)
        .unwrap_or_else(|| panic!("`{hint}` is emitted"));
    wat[start..]
        .lines()
        .nth(1)
        .filter(|line| line.trim_start().starts_with("(param "))
        .map_or(0, |line| line.matches("(param ").count())
}

/// How many parameters the blocks of `structured` take, and how many arguments its jumps hand.
fn parameters(structured: &mut EmissionModule) -> (usize, usize) {
    fn count(region: &EmissionBody, taken: &mut usize, handed: &mut usize) {
        if let EmissionTail::Jump(target) = region.tail() {
            *handed += target.params.len();
        }
        for (_, block) in region.blocks() {
            *taken += block.params.len();
            count(&block.region, taken, handed);
        }
    }

    let (mut taken, mut handed) = (0, 0);
    for region in structured.regions_mut() {
        count(region, &mut taken, &mut handed);
    }
    (taken, handed)
}

/// The names every region of `structured` binds, each with whether it is bound to a list, a tuple or a row.
fn bound(structured: &mut EmissionModule) -> BTreeMap<String, bool> {
    let mut names = BTreeMap::new();
    for region in structured.regions_mut() {
        collect(region, &mut names);
    }
    names
}

fn collect(region: &EmissionBody, names: &mut BTreeMap<String, bool>) {
    for (name, value) in region.values() {
        let built = matches!(
            value,
            EmissionValue::Pure(
                EmissionData::List(_) | EmissionData::Tuple(_) | EmissionData::Row(..)
            )
        );
        names.insert(name.as_string(), built);
    }
    for (_, block) in region.blocks() {
        collect(&block.region, names);
    }
}
