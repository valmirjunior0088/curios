# A host call crosses by its typed row

**Not refined yet.** A host call crosses by Wasmtime's untyped path, which builds a dynamic value of each parameter, rooting each reference, and checks each result's type, where a row typed as the module is linked would cross with neither. It waits on a prototype: what a typed row saves, and by which of two designs.

## What is wrong today

- `curios-native` links each row with `func_new` (`link`, `curios-native/src/engine.rs`), the untyped form.
- Under the recorder, `host_boundary_measurements`' record `01`, at `ecde5d0a8` (`xbench/records/host_boundary_measurements/01.toml`; `xbench/src/measurements/host_boundary.rs`), reads 200,000 `print("line\n")` over the scripted host at 941 ms [929, 953], the calls' `host::call` at 721 ms [710, 734] and the host's answer at 88 ms [85, 90]: the crossing is most of what a print costs.

## Known

- Wasmtime's typed form states no result of a concrete array type, which a reply is.
- Its unchecked form is `unsafe`, which the tree takes only by a design that names it before any code, beside the type that could carry the obligation instead.

## Open

- Which design a typed row is: the module declaring a row's results at the abstract array type and casting them, or the host taking the `unsafe` door.
- What either saves, read with nothing recording.

## Stages

1. **The prototype.** A row typed where the module is linked, by the cast, in a scratch copy of the tree, read by `host_boundary_measurements` with nothing recording beside the tree as it stands, the two interleaved on a quiet machine. It ends with this specification dropped, where the typed row saves nothing a reading tells from its span, or with the design chosen between the two.

## Verification and retirement

Stated once the prototype says there is something to deliver: a typed row that lands is verified by `host_boundary_measurements`' record, and retired with `curios-native`'s README stating how a row is linked.
