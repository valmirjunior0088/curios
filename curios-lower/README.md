# curios-lower

The compiler's first stage, which lowers a parsed unit to Curios/Core: it finds the modules the unit declares, resolves each name they write against the units in scope, undoes their sugar and hands the rest of the pipeline a flat `curios_core::Declarations`. That a surface feature is a tree node desugared here, never in the parser, is [Syntax forms are closed, semantics extend by witness](../documentation/design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md). Local architecture — the visibility algebra, the lowering's shape — belongs to the crate rustdoc.

It holds what that walk needs and what only the walk can say:

- **What resolution decides by itself**: the audit of what a public interface exposes, the lints of an import and of a declaration nothing uses, and the written sites no written name reads, handed to elaboration in each declaration's `curios_surface::Mints`, which the binder lints are decided from ([`curios-elab`](../curios-elab/README.md)).
- **What a later lowering of the same text reads** ([A lowering is kept where its text and the names it resolved stand](../documentation/design/compilation/a-lowering-is-kept-where-its-text-and-the-names-it-resolved-stand.md)).
- **What a finished unit is asked of its names**: what a place in its text names (`Text`), and what a module exposes and a path reaches (`Vantage`). They are answered here because they are read off what the lowering recorded and keeps to itself: each is an answer, and no table is handed out.

It does not hold the written language, the files a unit is read from or the names the compiler knows, which are [`curios-surface`](../curios-surface/README.md)'s; nor the documentation's record, which [`curios-unit`](../curios-unit/README.md) makes of a finished unit; nor any judgment of a type, which begins at `curios-elab`.
