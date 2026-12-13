//! The size-change engine without a checker: its algebra, composition, join, idempotence and the shape order, and its walk of a group, driven by a stand-in that reduces nothing.
//!
//! The probes that drive `group_totality` through a real `Driver` — including the `Walk::walk` position differential — live under `curios-analysis/tests/driven/`; its `main.rs` says why they are an integration test rather than a module here.

mod test_support;

mod algebra;
mod closure;
mod group;
