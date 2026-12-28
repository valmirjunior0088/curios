//! How the runtime links what a program imports: each name it defines once, and a program that imports one twice is refused before it runs, as a defect of Curios's own. The module is handed over as the emitter wrote it, since the optimizer drops an import nothing calls.

use {
    curios_abi::{Namespace, PANIC},
    curios_module::RootSource,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::Entrypoint,
    curios_wasm::{FuncName, Import, Names, to_bytes},
};

/// The compiler writes each import once, so a second import of `sys.panic` is the program and the runtime disagreeing: the run is refused, saying whose the defect is, and nothing of the program runs.
#[test]
fn a_program_that_imports_one_name_twice_is_refused_before_it_runs() {
    let entrypoint = "use /std/{Io, print}\ndef main() -> Io({}) => let _ = print(\"ran\")!; Io/pure(());\nmain()\n"
        .parse::<Entrypoint>()
        .expect("the program parses");
    let (mut module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("the program compiles");
    let type_name = module
        .imports()
        .iter()
        .find_map(|(namespace, name, import)| match import {
            Import::Func { type_name, .. }
                if namespace == Namespace::Sys.as_str() && name == PANIC =>
            {
                Some(type_name.clone())
            }
            _ => None,
        })
        .expect("every module imports `sys.panic`");
    module.add_import(
        Namespace::Sys.as_str(),
        PANIC,
        Import::Func {
            func_name: FuncName::from("panic_again"),
            type_name,
        },
    );
    let (system, io) = MockHost::builder().build();

    let bytes = to_bytes(&module, Names::Written).expect("the module keeps to its engines' limits");
    let code = curios_cranelift::compile(test_engine(), &bytes).expect("the module compiles");

    let refusal = Compiled::of(code, foreigns)
        .run(system, ForeignBindings::empty())
        .expect_err("refused")
        .to_string();

    assert!(
        refusal.contains("runtime refusal: the program imports `sys.panic` more than once"),
        "{refusal}"
    );
    assert_eq!(io.output(), b"");
}
