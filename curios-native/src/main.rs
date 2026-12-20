//! The launcher stub. A bundled Curios executable is this binary with a program's payload, the modules answering its `foreign` declarations, and the record naming them appended to its tail (see `curios`'s `compile` subcommand). At startup it reads its own image, recovers that bundle, links the modules, and runs the program on the runtime-only engine.
//!
//! **Whatever stops it is said on one line**, the tag of the stop and what there is to say of it: a built executable has no compiler beside it to draw a report, and what it says is what the compiler's own `run` says of the same stop.

use {
    curios_native::{
        Bundle, Compiled, DeclaredModule, GuestMap, MachineCode, OsHost, Stop, extract_bundle,
        plugin_bindings, shared_engine, start_engine,
    },
    std::{env, ffi::OsString, fs, process::ExitCode},
};

/// Recover the appended bundle from this executable's own tail. The tail format is [`Bundle`]'s, shared with the bundler.
fn bundle() -> Result<Bundle, Stop> {
    let exe = env::current_exe().map_err(|error| {
        Stop::of(
            "host failure",
            format_args!("this executable could not be located: {error}"),
        )
    })?;

    let image = fs::read(&exe).map_err(|error| {
        Stop::of(
            "host failure",
            format_args!("{} could not be read: {error}", exe.display()),
        )
    })?;

    extract_bundle(&image)
}

fn main() -> ExitCode {
    // argv crosses to the guest as the bytes the OS handed over, argv[0], this executable, through `/std/Proc/program` and the rest through `/std/Proc/args`; `env::args` would panic on an argument that is not UTF-8, which the row promises to carry.
    let args = env::args_os().map(OsString::into_encoded_bytes).collect();

    let launch = || {
        // A compiled program writes no map a sampler would read: that is the compiler's, asked by `--profile`.
        start_engine(GuestMap::Unwritten).map_err(|refusal| Stop::of("host failure", refusal))?;
        let bundle = bundle()?;
        let engine = shared_engine()?;

        // Every module the bundle carries is machine code this engine emitted: nothing here compiles, which is what keeps a backend out of this binary. `plugin_bindings` still holds each export to the row it answers, so a bundle whose modules and declarations disagree is refused here exactly as it would have been at `curios run`.
        let declared = bundle
            .plugins
            .into_iter()
            .map(|plugin| {
                // SAFETY: the payload is what this executable's own tail carries, written out by the compiler that embedded this launcher from the module it had resolved, past the point any other producer could substitute it, and checked against the digest written beside it, so a byte damaged since was refused before here. The wasmtime pin is one row, so the engine that wrote it and this one cannot drift, and wasmtime's own stamp inside the artifact stays the backstop.
                let code = unsafe { MachineCode::deserialize(engine, &plugin.payload) }.map_err(|error| {
                    Stop::of(
                        "corrupt bundle",
                        format_args!(
                            "the module `{}` of `/{}` is no machine code this engine accepts: {error}",
                            plugin.name, plugin.package
                        ),
                    )
                })?;

                Ok(DeclaredModule {
                    package: plugin.package,
                    name: plugin.name,
                    code,
                    answers: plugin.answers,
                })
            })
            .collect::<Result<Vec<_>, Stop>>()?;

        let bindings = plugin_bindings(&bundle.foreigns, declared)?;

        // SAFETY: the payload is what this executable's own tail carries, appended by the compiler that embedded this launcher and checked against the digest written beside it.
        let program = unsafe { Compiled::deserialize(engine, &bundle.program, bundle.foreigns) }
            .map_err(|error| Stop::of("corrupt bundle", error))?;

        program.run(OsHost::with_args(args), bindings)
    };

    match launch() {
        Ok(code) => ExitCode::from(code),
        Err(stop) => {
            eprintln!("{stop}");

            ExitCode::FAILURE
        }
    }
}
