# curios-tracing

The macros a site instruments with, `profile!`, `sample!` and `judged!`, and `heard`, which a spawner hands a thread so it hears what its spawner heard, over `tracing`'s callsites and nothing else: the recorder, [`curios-profile`](../curios-profile/README.md), implements its subscriber interface through this crate, and what it makes of the macros is its own.

## Design

### A span is this crate's macro, not `tracing::instrument`

**Decision.** A site instruments with `profile!`, `sample!` and `judged!`, which expand to `$crate::tracing::…` and ask nothing of the caller: `profile!`, written as a function's first statement, times the function, and its `=>` form times one expression; `sample!` records a magnitude as the one reading a recorder holds it by, an event carrying `value`; `judged!` opens a span holding a judgment's question, with room for the outcome its site records once the rule returns. The macros are a crate of their own, which takes `tracing` alone.

**Rationale.** What instruments reaches from the foundation of the compiler to the runtime, and the runtime is the slim launcher's, which takes nothing of the compiler's: a crate holding the macros and `tracing` alone is one every instrumenting crate can take, so the trusted base, the prelude's build and the launcher reach `tracing` and no recorder, and the launcher no more than that. `tracing::instrument`'s expansion requires a crate literally named `tracing` in the invoking crate's extern prelude, so it cannot be re-exported, and every instrumenting crate would name `tracing` itself; and its procedural macro would write code inside the checkers. A guard the macro binds is one no site writes, and a magnitude's field is spelled in `sample!` alone, where a site writing `tracing` itself would spell it at each of its sites and a misspelt one would be read as no magnitude.

**Rejected.** `tracing` written at every site: a guard bound by hand at every span, and the field a magnitude is read by restated at every sample. The macros in `curios-common`, the foundation every stage takes: the runtime instruments too, and taking them there would put the whole foundation into the slim launcher.

### A thread hears what its spawner heard

**Decision.** A thread the compiler or the runtime spawns to do work runs it under `heard`, which captures the recorder its spawner hears and sets it on the thread: the guest's stack, and the language server's analyst.

**Rationale.** A recorder set for one thread, as a measurement's phase and a test set theirs, hears nothing a thread spawned under it does, and the threads that do the work are where its costs are. One installed for the whole process is every thread's already, so handing it on changes nothing there. One function is one way a thread is handed its recorder.

**Rejected.** Each spawner capturing the recorder by `tracing`'s dispatcher itself, as the guest's stack did: the capture written again at every spawner, and a spawner that forgets it is a thread whose costs no phase hears.
