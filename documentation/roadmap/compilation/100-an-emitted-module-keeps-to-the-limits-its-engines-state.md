# An emitted module keeps to the limits its engines state

A program every stage accepts may be emitted as a module an engine refuses. Such a module is valid WebAssembly: what it passes is a size limit, which each engine states for itself. Every limit is stated once and each module is held to it; this specification emits within them.

**Every stage has landed; its next step is its retirement.**

## The rule

- **One envelope.** Each limit is the smallest figure any engine states (`Envelope`, `curios-wasm/src/envelope.rs`). Every target gets the same module, and nothing asks which engine will run it. Where the engines cannot all be met within reason, Wasmtime is.
- **A program is accepted whatever its size.** What grows with the program is emitted in a form that stays inside the envelope. [A shape past the engine's limits spills into a trailing struct](../../../curios-emit/README.md#a-shape-past-the-engines-limits-spills-into-a-trailing-struct) already decides it for structs and signatures, and rejects refusing a program for its width.
- **The encoder holds it.** A module past a limit is the compiler's fault, never the program's, reported with the limit, the count and the function.

## What is left to the report

A function's body, its locals held at once and its globals are left to the encoder's report. A literal of 500,000 constants is inside all three.

## Peers

- **Dart** met the literal's limit the same way, as a page that failed to load: an `array.new_fixed` of 10,890 elements, "maximum is 10000" ([dart-lang/sdk#55396](https://github.com/dart-lang/sdk/issues/55396)). Its fix makes a larger array by `array.new` or `array.new_default` ([c7834b6](https://dart.googlesource.com/sdk/+/c7834b676494a212e076da3fe39de38d663cbe5d)). Adopted, at every length rather than past the limit.
- **LLVM** without optimization passes the limit on locals for some functions of a Rust library, and the user meets it in the engine ([llvm-bugs](https://www.mail-archive.com/llvm-bugs@lists.llvm.org/msg95461.html)). To avoid: a limit that only the engine states.
- **Firefox's baseline compiler** gives each local a slot of its frame whether or not it is live, and its authors leave it to toolchains to keep locals down ([bug 1409124](https://bugzilla.mozilla.org/show_bug.cgi?id=1409124)). Adopted: an arm's constants are bound in its arm.
- **SpiderMonkey** lowered its limit on `br_table` to V8's ([bug 1971581](https://bugzilla.mozilla.org/show_bug.cgi?id=1971581)): a limit no standard states is one all the same.

## Not part of this

A float conversion that loses its count past 2³¹ bits is [a finding of its own](000-findings.md): a number the compiled program holds in too few bits, with no engine's limit involved.

## Verification and retirement

`curios-wasm`'s, `curios-emit`'s, `curios`'s, `curios-prelude`'s and `curios-browser`'s suites pass. The programs of the table above run at and past each limit, their native answers alike and their pages' modules compiled in Node. When the last stage lands, the README decision on spilling is restated as the rule above, naming what keeps each limit, and this file is deleted.
