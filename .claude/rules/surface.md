---
paths:
  - "curios-surface/**"
  - "curios-module/**"
  - "curios-parse/**"
  - "curios-print/**"
---

# The surface: parsing, printing, lowering

- A change to the grammar, the syntax tree or printing also reaches `curios-module/src/into_core/`, `curios-surface/src/from_core.rs`, which builds the tree a report prints through, the parser tests, `documentation/language.md`, and `editors/tree-sitter/curios/grammar.js` with its committed `src/` — a Curios/Core form also `editors/tree-sitter/curios-core/grammar.js` with its own, the Zed and TextMate grammars of `.crsc`, and their samples under `editors/textmate/tests/`.
- The tree keeps sugar verbatim so a term prints back as written; sugar is undone only while lowering.
- A failure the parse goes on past is carried and told where the parse stops short of it ([its decision](../../curios-parse/README.md#a-parse-that-stops-short-of-a-failure-it-dropped-fails-as-that-one)), so no alternative commits merely to be heard. One commits once it has read the prefix that discriminates it, where its refusal is to be told over whatever another reading reaches or a broken item is to be resumed past, and asks for it explicitly rather than inferring it from consumption. A reader that judges a word it read declines at the word (`and_then`), and a form that is there only to refuse looks before it reads (`look_ahead`).
- The surface `Intrinsic` is core's enum over the surface term, and what the parser writes down is a `Literal`.
