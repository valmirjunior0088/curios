//! The Curios compiler in the browser, for a browser build (`cargo xtask bundle build`: `cargo build` for wasm32, then `--target web` bindings — no `wasm-pack`): a wasm-bindgen export of the pure compile pipeline, [`compile`]. Running what it compiles is `curios-browser`'s, whose `run` the same bundle exports, and the rows `compile` hands back are rendered by it, so the playground's two calls agree on one description of a program.

use {
    curios_common::{CompilerFault, Kind, Report, Style, runs},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::{Entrypoint, RootSource},
    curios_wasm::{Names, to_bytes},
    js_sys::{Array, JSON, Object, Reflect, Uint8Array},
    std::panic,
    wasm_bindgen::prelude::*,
};

// `run` is exported by the crate that owns running a program in the browser; naming that crate is what links it into the bundle.
use curios_browser as _;

fn set(target: &Object, key: &str, value: &JsValue) {
    Reflect::set(target, &JsValue::from_str(key), value).expect("Reflect::set on a plain object");
}

/// Compile `source` (no external module imports — see `RootSource::none()`) to `{ program, foreigns }`: the wasm module bytes, carrying the module's name and its functions' where `names` asks for them ([`Names`]), and the program's own `foreign` rows as plain data, one `{ name, params, results }` each, `never: true` in place of `results` where a row does not return. `run` takes the object whole, and implements each row through `hooks.foreign`, keyed by the row's `name`.
///
/// A refusal is thrown as the runs of its report, `{ text, role }` each in order, `role` the name of the role the terminal paints the run in — `bold`, `dim`, `troubled` or `aside` — and absent where it is plain ([`curios_common::runs`]): a page paints them as the terminal does, and their texts joined are the report a reader who sees no colour reads.
#[wasm_bindgen]
pub fn compile(source: &str, names: bool) -> Result<Object, JsValue> {
    let entrypoint = source
        .parse::<Entrypoint>()
        .map_err(|error| refused(&error.report().rendered(Kind::Error, &PAINTED)))?;

    // How the native compiler judges, so a program that compiles in the playground compiles at the command line and the reverse. A wall-clock bound could not promise that: the tab and the terminal are different machines.
    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .map_err(|error| refused(&error.rendered(&PAINTED)))?;
    let names = if names {
        Names::Written
    } else {
        Names::Omitted
    };
    let program = to_bytes(&module, names)
        .map_err(|exceeded| refused(&exceeded.report().rendered(Kind::Error, &PAINTED)))?;

    let compiled = Object::new();
    set(&compiled, "program", &Uint8Array::from(program.as_slice()));
    set(
        &compiled,
        "foreigns",
        &JSON::parse(&curios_browser::rows(&foreigns)).expect("the rows render as JSON"),
    );

    Ok(compiled)
}

/// Set as each instance starts: a panic of the compiler's, which on `wasm32` ends in a trap, is first thrown to the page as `{ panicked, at, compiling }`, what the panic said, where it stopped and what it was compiling, each `undefined` where that is not known ([`CompilerFault::hooked`]), so the bundle's entry, `curios.mjs`, tells the compiler's own fault from a stop of the engine's by the hook having run, and never by what the engine threw.
#[wasm_bindgen(start)]
pub fn start() {
    panic::set_hook(Box::new(|panicked| {
        let Some(fault) = CompilerFault::hooked(panicked) else {
            return;
        };
        let thrown = Object::new();
        set(&thrown, "panicked", &JsValue::from(fault.said));
        set(&thrown, "at", &JsValue::from(fault.at));
        set(&thrown, "compiling", &JsValue::from(fault.compiling));
        wasm_bindgen::throw_val(thrown.into());
    }));
}

/// The report of a compile the compiler's own panic ended, thrown by the bundle's entry from the fresh instance it starts: [`compile`]'s refusals' runs, the panic's report as the command line writes it ([`CompilerFault::report`]), from `said`, `at` and `compiling`, what the hook threw, and then what became of the program. A fault no program earns, and no verdict on the program.
#[wasm_bindgen]
pub fn faulted(said: Option<String>, at: Option<String>, compiling: Option<String>) -> JsValue {
    refused(
        &CompilerFault {
            said,
            at,
            compiling,
            frames: None,
        }
        .report()
        .stating("the program was not judged")
        .stating("the next one is compiled from a fresh start")
        .rendered(Kind::Error, &PAINTED),
    )
}

/// The report of a compile the page's engine stopped before it finished, thrown by the bundle's entry from the fresh instance it starts: [`compile`]'s refusals' runs, quoting `said`, what the engine threw, as it said it. No verdict on the program: no engine's figure is stated, and the command line, whose stack grows with its memory, judges it.
#[wasm_bindgen]
pub fn stopped(said: &str) -> JsValue {
    refused(
        &Report::unlocated("compiler stopped")
            .stating(format!(
                "this page's engine stopped the compiler before it finished: {said}"
            ))
            .stating("the program was not judged")
            .stating("the next one is compiled from a fresh start")
            .stating("the command line, whose stack grows with its memory, judges it")
            .trying("curios check -")
            .rendered(Kind::Error, &PAINTED),
    )
}

/// How a page reads a report: in colour, standing nowhere.
const PAINTED: Style = Style {
    here: None,
    painted: true,
};

/// A report painted as the terminal paints it, as the runs a page paints: `{ text, role }` each, `role` absent where the run is plain.
fn refused(painted: &str) -> JsValue {
    let read = Array::new();
    for (role, text) in runs(painted) {
        let run = Object::new();
        set(&run, "text", &JsValue::from_str(&text));
        if let Some(role) = role {
            set(&run, "role", &JsValue::from_str(role.name()));
        }
        read.push(&run);
    }
    read.into()
}
