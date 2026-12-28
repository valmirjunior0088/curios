//! The launcher stub. A bundled Curios executable is this binary with a program's payload, the modules answering its `foreign` declarations, and the record naming them appended to its tail (see `curios`'s `compile` subcommand). At startup it reads its own image, recovers that bundle, links the modules, and runs the program on the runtime-only engine.
//!
//! **Whatever stops it is said on one line**, the tag of the stop and what there is to say of it: a built executable has no compiler beside it to draw a report, and what it says is what the compiler's own `run` says of the same stop. A panic of the runtime's is said so too ([`fault_line`]), under `compiler fault`, and the executable ends with 101.

use {
    curios_native::{
        Bundle, Compiled, DeclaredModule, GuestMap, MachineCode, OsHost, Stop, end_as_signalled,
        extract_bundle, fault_line, plugin_bindings, shared_engine, start_engine,
        write_standard_error,
    },
    std::{
        backtrace::{Backtrace, BacktraceStatus},
        env,
        ffi::OsString,
        fs, panic,
        process::ExitCode,
    },
};

/// Have a panic say whose it is from here on, on its one line ([`fault_line`]), the frames it stopped in after it where `RUST_BACKTRACE` asks for them. A standard error that refuses the line leaves the panic nobody to tell, as the farewell's does ([`curios_native::standard_error_farewell`]).
fn report_faults() {
    panic::set_hook(Box::new(|panicked| {
        let line = fault_line(panicked.payload_as_str(), panicked.location());
        let frames = Backtrace::capture();
        let told = match frames.status() == BacktraceStatus::Captured {
            true => format!("{line}\n{frames}\n"),
            false => format!("{line}\n"),
        };
        let _ = write_standard_error(told.as_bytes());
    }));
}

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
    report_faults();
    // argv crosses to the guest as the bytes the OS handed over, argv[0], this executable, through `/std/Proc/program` and the rest through `/std/Proc/args`; `env::args` would panic on an argument that is not UTF-8, which the row promises to carry.
    let args = env::args_os().map(OsString::into_encoded_bytes).collect();

    let host = OsHost::with_args(args);
    // Held past the run, so what stopped the program is said before its writes are waited for.
    let last_writes = host.last_writes();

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
                let code = unsafe { MachineCode::deserialize(engine, &plugin.payload) }.map_err(
                    |error| {
                        Stop::of(
                            "corrupt bundle",
                            format_args!(
                                "this engine does not accept the module `{}` of `/{}`: {error}",
                                plugin.name, plugin.package
                            ),
                        )
                    },
                )?;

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

        program.run(host, bindings)
    };

    let ended = match launch() {
        Ok(code) => ExitCode::from(code),
        Err(stop) => {
            last_writes.errors_written();
            let _ = write_standard_error(format!("{stop}\n").as_bytes());

            ExitCode::FAILURE
        }
    };
    // Ahead of the signal, which would cut them short.
    drop(last_writes);
    end_as_signalled();

    ended
}
