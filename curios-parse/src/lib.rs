//! The parser combinator DSL: `FnOnce`-based, with freely backtracking ordered choice that an alternative stops with [`commit`], packrat memoization via [`memoize`], and byte-offset errors reported with the line they stand in and marks under it. The engine behind both the `.crs` surface grammar (`curios-surface`) and the WAT parser (`curios-wasm`).
//!
//! Why a parser is a function of the input, why choice backtracks until an alternative commits, why a place ends where written text ended, why a run owns what a parse remembers, and why memoization is packrat keyed by the parser's own function and offset are `README.md`'s decisions; why this and `curios-print` are separate crates is `curios-print/README.md`'s.

mod state;
pub use state::ParserState;

mod error;
pub use error::{ParserError, Stated};

mod parser;
pub use parser::{
    Boxed, Built, IntoParser, Parsed, Parser, Ready, closing, commit, contested, expecting,
    look_ahead, production, tagging, trivia, uncommit,
};

mod dropped;
use dropped::*;

mod memo;
pub use memo::memoize;
use memo::*;

mod run;
use run::*;
pub use run::{RUN_PARSER, Ran, kept, run_parser};

mod primitive;
pub use primitive::{
    ahead, decline_at, fail, fail_after, fail_at, fail_from, is_blank, miss, not_ahead, obtained,
    preceded_by_space, pure, raise, refusal, settled, shown, standing, take_eof, take_exact,
    take_keyword, take_n, take_while, unseen,
};

mod span;
pub use span::{Mark, ended, mark, placed, spanned};

mod repeat;
pub use repeat::{
    Breakage, Recovered, Repeated, many0, many1, recover, recover_until, sep_by0_trailing,
    sep_by1_trailing,
};

#[cfg(test)]
mod tests;
