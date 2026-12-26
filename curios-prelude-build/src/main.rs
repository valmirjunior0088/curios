//! Makes the prelude's images in the directory it is handed, where the ones there are of another state of their sources ([`make`]).

use {
    curios_prelude_build::make,
    std::{env, path::Path, process::ExitCode},
};

fn main() -> ExitCode {
    let arguments = env::args_os().skip(1).collect::<Vec<_>>();
    let made = match arguments.as_slice() {
        [directory] => make(Path::new(directory)),
        _ => Err(
            "this program takes the directory it files the standard library's images in: `cargo xtask compiler prelude` runs it"
                .to_owned(),
        ),
    };

    match made {
        Ok(()) => ExitCode::SUCCESS,
        Err(refusal) => {
            eprintln!("error: {refusal}");
            ExitCode::FAILURE
        }
    }
}
