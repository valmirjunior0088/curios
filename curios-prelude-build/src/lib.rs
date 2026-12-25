//! The fixed prelude's build: `/sys`'s roster and `/std` as authored, and the work that lowers, elaborates, certifies and erases the two into the certified units `curios-prelude` embeds.
//!
//! This crate's program, `prelude`, is [`with_images`]: it runs [`compile()`] where the images are of another state of their sources, and `curios-prelude`'s build script takes what it made; the bench's `prelude_build_measurements` takes the same work under a recorder; and the suites that read the library or the roster ask [`std_directory`], [`std_source`] and [`sys_module()`]. Why the build is a crate of its own, what `/sys` holds and how `/std` is laid out are `README.md`'s decisions.

mod compile;
pub use compile::{compile, image_files, prelude_roots};

mod maker;
pub use maker::with_images;

mod std_module;
pub use std_module::{std_directory, std_source};

mod sys_module;
pub use sys_module::{sys_module, sys_source};
