# A foreign module answers in a page

**Not refined yet.** This specification reserves linking a WebAssembly module a package names to answer `foreign` declarations where a row's `browser` table names it. It is not an implementation plan: it waits for its consumer, a program that needs a module in a page, and is refined for that consumer alone. The shapes such a module marshals are [a specification of their own](300-a-foreign-module-speaks-past-scalars.md), and neither waits on the other.

## What is known

- **The native link is the model.** `curios-native/src/plugin.rs` fills a module into `ForeignBindings`, copying between the guest's GC arrays and the module's linear memory host-side. It refuses a module that imports anything, naming every import, and instantiates one per row. `curios-abi` is the wire contract's source of truth, and the browser's port is JavaScript beside the harness's `checked` adapter, the two held to agree (`.claude/rules/host.md`).
- **A row has one delivery a target** ([A foreign row states a delivery for each target](../../design/tooling/a-foreign-row-states-a-delivery-for-each-target.md)). A module that answers on both targets is named in both tables, so nothing chooses between a module and a gateway for one declaration.

## A module in a page

**What is missing.** A browser delivery is a JavaScript gateway, so a module a package answers natively through a row's `native` table reaches a page only through a gateway the author writes, which instantiates the module and copies every byte string into and out of its memory by hand, against nothing that holds the copy to the row.

**What is not known.** No browser ships WebAssembly type reflection without a flag, so what `Plugin::of` checks of each export natively is checked where the page is assembled; how the compiler reads a module's export types there without compiling it with Cranelift is the first question its refinement answers.

## Completion and retirement

The delivery records its contract in `curios-abi`, `curios-native`'s README and the harness as it lands; once nothing cites this file, it is deleted.
