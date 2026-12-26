//! What the harness is configured with that no program changes: the codes it answers with, the standard streams' constants, the report of a program suspended on nothing, and the name each host row is declared under beside the host method that answers it. Everything is read off `curios-abi`, so the browser cannot drift from the compiler and the native host as a hand-copied constants file could, and rendered once, as JSON.

use {
    curios_abi::{DEADLOCK, DEFECT, ErrnoCodes, Failure, HostOp, StdioCodes, code_sets},
    serde_json::{Map, Value, json},
};

/// The harness's configuration, as JSON.
///
/// - `status`: every status code under its constant's name, as a decimal string, since a code is a `Nat` the harness answers as a `BigInt` and JSON carries no integer past 2⁵³ exactly.
/// - `stdio`: the numbers the standard streams are, which is what they cross as.
/// - `deadlock`: what a host reports of a program suspended on nothing.
/// - `defect`: what closes a stop only a defect of Curios's own brings about.
/// - `rows`: the name the standard library declares each host row under, beside the host method that answers it.
///
/// The code sets the harness answers no row with are left out, which is every set but the statuses.
pub fn configuration() -> String {
    let mut configuration = Map::new();

    // The table is a set of `curios-abi`'s table of codes, every code the guest reads under its constant's name, so a code has one value on both sides of the wire by being read from one row. A failure the harness answers by an errno of its own crosses in the status lane, as any host's does.
    let statuses = code_sets()
        .into_iter()
        .find(|set| set.name == "status")
        .expect("the table holds the statuses");
    configuration.insert(
        statuses.name.to_string(),
        Value::Object(
            statuses
                .codes
                .iter()
                .map(|code| (code.constant, code.value))
                .chain([("EBADF", Failure::Other(ErrnoCodes::EBADF).code())])
                .map(|(constant, value)| (constant.to_string(), Value::from(value.to_string())))
                .collect(),
        ),
    );

    configuration.insert(
        "stdio".to_string(),
        json!({
            "STDIN": StdioCodes::STDIN,
            "STDOUT": StdioCodes::STDOUT,
            "STDERR": StdioCodes::STDERR,
        }),
    );
    configuration.insert("deadlock".to_string(), Value::from(DEADLOCK));
    configuration.insert("defect".to_string(), Value::from(DEFECT));
    configuration.insert(
        "rows".to_string(),
        Value::Object(
            HostOp::ALL
                .iter()
                .map(|op| (op.declared(), Value::from(op.name())))
                .collect(),
        ),
    );

    Value::Object(configuration).to_string()
}
