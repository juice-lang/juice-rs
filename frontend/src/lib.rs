#![feature(
    assert_matches,
    iter_advance_by,
    macro_metavar_expr,
    non_exhaustive_omitted_patterns_lint,
    once_cell_try_insert,
    trait_alias
)]
#![warn(non_exhaustive_omitted_patterns)]

mod ast;
mod diag;
mod error;
mod parser;
mod runner;
mod source_loc;
mod source_manager;

pub(crate) use crate::error::{Error, Result};
pub use crate::runner::{Action as RunnerAction, Args as RunnerArgs, Runner};
