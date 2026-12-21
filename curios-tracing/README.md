# curios-tracing

The macros a site instruments with, `profile!`, `sample!` and `judged!`, each writing a static site of this crate where it is used, the judgment `judged!` opens, and the `Recorder` that hears them, with its scopings: `heard_by` for a thread, `install` for the process, and `heard`, which a spawner hands a thread so it hears what its spawner heard; over `tracing-core`'s callsites and dispatch and `tracing`'s spans. The recorder, [`curios-profile`](../curios-profile/README.md), implements the trait, and what it makes of the sites is its own.

## Design

### A span is this crate's macro, not `tracing::instrument`

**Decision.** A site instruments with `profile!`, `sample!` and `judged!`, which ask nothing of the caller: `profile!`, written as a function's first statement, times the function, and its `=>` form times one expression; `sample!` records a magnitude as the one reading a recorder holds it by, an event carrying `value`; `judged!` opens a judgment holding its question, on which its site records what the rule concluded once it returns. The macros are a crate of their own, which takes `tracing` and `tracing-core` alone.

**Rationale.** What instruments reaches from the foundation of the compiler to the runtime, and the runtime is the slim launcher's, which takes nothing of the compiler's: a crate holding the macros, `tracing` and `tracing-core` alone is one every instrumenting crate can take, so the trusted base, the prelude's build and the launcher reach those two and no recorder, and the launcher no more than that. `tracing::instrument`'s expansion requires a crate literally named `tracing` in the invoking crate's extern prelude, so every instrumenting crate would name `tracing` itself; and its procedural macro would write code inside the checkers. A guard the macro binds is one no site writes, and a magnitude's field is spelled in `sample!` alone, where a site writing `tracing` itself would spell it at each of its sites and a misspelt one would be read as no magnitude.

**Rejected.** `tracing` written at every site: a guard bound by hand at every span, and the field a magnitude is read by restated at every sample. The macros in `curios-common`, the foundation every stage takes: the runtime instruments too, and taking them there would put the whole foundation into the slim launcher.

### A site is this crate's, and speaks its words

**Decision.** Each macro writes a `static` `Site` that names itself, made of what `tracing-core` publishes a callsite of — `Metadata::new`, `FieldSet::new`, `DefaultCallsite::new` and `identify_callsite!` — and guarded as `tracing`'s macros guard theirs: the maximum level a recorder asked for read inline, one relaxed load, and the site's interest asked past it, out of line, so a site nobody listens to builds nothing and evaluates no field. Its values are made by `FieldSet::value_set_all`. What a caller writes is this crate's: a field is `name = value`, a number or a bool by value, a text, or anything shown by its `Display` by reference, unformatted until a recorder that listens formats it; a judgment is a `Judgment`, whose question `judged!` writes, what it carries from where it opens a method of its `Opening`, and what is recorded of it after a method of its own, so a field that is no method does not compile; and what a judgment concluded is an `Outcome`. The fields a recorder tells a judgment and its flows by, `question`, `flow_in` and `flow_out`, are a judgment's own: a `profile!` field named as one is refused where its site's static is built.

**Rationale.** A site that expands to `tracing`'s macros writes `tracing`'s field syntax and needs a path to `tracing` in the crate that calls it, so every caller reads `tracing` beside this crate and a field misspelt there is one no recorder writes; a site of this crate's own is a change of one crate where `tracing` changes. `value_set_all` is hidden from `tracing-core`'s documentation as its macros' own, and is the one item below its documented surface this crate takes: every expansion of a `tracing` 0.1 macro calls it or `value_set` in the crate that instruments, so neither can go within 0.1. A shown value handed by reference keeps its formatting where it is today, inside the recorder's own work, which the recorder counts apart from every slice.

**Rejected.** Expansions through `tracing`'s macros behind a re-export hidden from the documentation: every word a caller writes would be this crate's, but the re-export would stay, and what a judgment records once its rule returns would be written by its field's name, so a misspelt one is recorded nowhere. `%` and `?` kept as this crate's words for a shown value: a site reads as `tracing`'s syntax with no `tracing` beneath it. A shown value formatted at the site: the allocation of its text would be charged to the slice the site opens in. An outcome written as one of five texts: any text could be recorded as one.

### A recorder is this crate's trait

**Decision.** What hears the sites is a `Recorder`: asked whether it hears the instrument that wrote a site — as the site is first reached, again whenever a recorder is set, and at every reach where the recorders standing answer apart — it hears a span created, recorded onto, entered, exited and closed, and a sample, each with the values its site wrote, read as `Value`s and `Reading`s, and a flow apart, as the number it was written as. A span's id and its shared handles are this crate's, kept by the one subscriber it implements for every recorder, and so is a recorder's scoping. Every callback runs inside the recorder's `own`, so reading the values, a shown one's formatting among them, is the recorder's own work.

**Rationale.** A recorder that implements `tracing`'s subscriber reads `tracing`'s ids, attributes and visitor, and tells a flow from any other field by the name it was written under. What a recorder needs of a site — the instrument that wrote it, its name and module, its values — is less than that, and stated once here, every recorder reads it alike: `curios-profile`'s, and a suite's that counts what it hears.

**Rejected.** Each recorder implementing `tracing`'s subscriber: every recorder reads the dependency, and a flow written as anything but a number is no flow, dropped without a word.

### A thread hears what its spawner heard

**Decision.** A thread the compiler or the runtime spawns to do work runs it under `heard`, which captures the recorder its spawner hears and sets it on the thread: the guest's stack, and the language server's analyst.

**Rationale.** A recorder set for one thread, as a measurement's phase and a test set theirs, hears nothing a thread spawned under it does, and the threads that do the work are where its costs are. One installed for the whole process is every thread's already, so handing it on changes nothing there. One function is one way a thread is handed its recorder.

**Rejected.** Each spawner capturing the recorder by `tracing`'s dispatcher itself, as the guest's stack did: the capture written again at every spawner, and a spawner that forgets it is a thread whose costs no phase hears.
