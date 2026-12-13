//! The shared analyses, exercised through a real checker.
//!
//! These are an integration test rather than unit tests beside the analyses for a structural reason, not a filing one. Every analysis on that seam is written against `Driver`/`Judge`, and what a `Judge` answers is a checker's typing and conversion, so testing one needs a *real* checker. The only ones in the workspace are `curios-cert`'s `Certifier` and the elaborator's `Context`, and both sit above `curios-analysis`. A test-only `Judge` would be a third checker, which is exactly what nobody should write; a test-only `Driver` that reduces nothing is none, and the suites beside the analyses hold two.
//!
//! A dev-dependency cycle does not solve it either: a `#[cfg(test)]` module inside `curios-analysis` compiles that crate a second time, so `Certifier`'s `Judge` implementation would be against the *other* copy and the trait bound would not hold. An integration test links the real libraries, which is why these suites are here and not there.
//!
//! What stays beside the analyses is everything that needs no checker at all — the polarity lattice's own laws, the size-change matrix algebra, the readings through local definitions. Those are unit tests of pure functions and belong beside them.

mod test_support;

mod arm_heads;
mod circuit;
mod classification;
mod forcing;
mod obtained;
mod positivity;
mod reduced;
mod walk;
