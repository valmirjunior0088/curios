//! What the compiler says of a defect of its own, wherever it says it: a panic's report, and a refusal of the compiler's own making that stops before it does harm.

/// The line that closes what the compiler says of a defect of its own: whose it is, and where it is reported, the workspace's repository as its manifest states it.
pub const DEFECT_LINE: &str = concat!(
    "a bug of the compiler's: report it at ",
    env!("CARGO_PKG_REPOSITORY"),
    "/issues"
);
