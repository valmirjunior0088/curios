//! Makes the prelude's images in the directory it is handed, where the ones there are of another state of their sources ([`make`]).

use {
    curios_prelude_build::make,
    std::{
        env,
        path::Path,
        process::ExitCode,
        time::{Duration, UNIX_EPOCH},
    },
};

fn main() -> ExitCode {
    let arguments = env::args_os().skip(1).collect::<Vec<_>>();
    let made = match arguments.as_slice() {
        [directory, started] => started
            .to_str()
            .and_then(|started| started.parse().ok())
            .map(|started| UNIX_EPOCH + Duration::from_nanos(started))
            .ok_or_else(|| {
                format!(
                    "`{}` is no time: it is the nanoseconds from the epoch to when this program's build was asked for",
                    started.display()
                )
            })
            .and_then(|started| make(Path::new(directory), started)),
        _ => Err(
            "this program takes the directory it files the standard library's images in, then when its build was asked for: `cargo xtask compiler prelude` runs it"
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
