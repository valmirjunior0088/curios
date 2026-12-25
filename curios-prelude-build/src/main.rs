//! Makes the prelude's images where they are of another state of their sources, then runs the cargo command it is handed, if any, in its own place ([`with_images`]).

use {
    curios_prelude_build::with_images,
    std::{env, process::ExitCode},
};

fn main() -> ExitCode {
    match with_images(env::args_os().skip(1).collect()) {
        Ok(()) => ExitCode::SUCCESS,
        Err(refusal) => {
            eprintln!("error: {refusal}");
            ExitCode::FAILURE
        }
    }
}
