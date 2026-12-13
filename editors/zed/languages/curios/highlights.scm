; Captures for the `curios` grammar in `editors/tree-sitter/curios`. Zed reads a language's queries from its own directory alone — the grammar ships no `queries/` — so this is the one statement of them, and `curios-core/highlights.scm` restates its captures of the nodes Curios/Core's grammar keeps, kept in step by hand; `cargo xtask tree-sitter test` compiles each against its grammar so a renamed node cannot orphan a capture silently.

(comment) @comment
; A documentation comment is a comment the grammar reads like any other, opening with `---`.
((comment) @comment.doc
  (#match? @comment.doc "^---"))

; Keywords, including the contextual ones — the grammar only lexes `concept`, `satisfy`, `test` and `and` as keywords in their positions.
[
  "let"
  "and"
  "mod"
  "use"
  "pub"
  "end"
  "induct"
  "struct"
  "concept"
  "satisfy"
  "foreign"
  "test"
  "match"
] @keyword

(sort) @type.builtin
(boolean) @boolean
(number) @number
(string) @string
(block_string) @string
(escape_sequence) @string.escape
(character) @string.special.symbol
; A goal is its own capture, falling back to `punctuation` rather than `punctuation.special`: the default themes paint the latter red, and a hole the author wrote on purpose is not an alarm.
(goal) @punctuation.goal
(held) @punctuation

; Definitions.
(let_member name: (identifier) @function)
(foreign_item name: (identifier) @function)
(test_item name: (identifier) @function)
(let_binding pattern: (identifier) @variable)
(let_binding pattern: (identifier) @function parameters: (sugar_parameters))
; `@namespace` rather than `@module`: every theme Zed ships styles the one and none the other.
(mod_item name: (identifier) @namespace)
(induct_body name: (identifier) @type)
(struct_member name: (identifier) @type)
(concept_member name: (identifier) @type.interface)
(satisfy_member concept: (path (identifier) @type.interface .))
(constructor name: (identifier) @constructor)
(constructor_pattern name: (identifier) @constructor)

; Fields and labels. `@variable.member` rather than `@property`: Zed falls back to `variable` for the suffix, so a field reads as the variable it names in every theme, where `property` shares the alarm red of `variable.parameter` in the default ones.
(field_declaration name: (identifier) @variable.member)
(field_definition name: (identifier) @variable.member)
(pattern_field name: (identifier) @variable.member)
(match_pattern_field name: (identifier) @variable.member)
(field_identifier) @variable.member
; A concept's field is a method, a function the concept's witnesses give.
(concept_field (field_declaration name: (identifier) @function.method))

; Binders. Plain `@variable` rather than `@variable.parameter`: a binder and its uses are the same name, and a theme that paints the two apart makes every function head read as an alarm.
(type_parameter name: (identifier) @variable)
(index name: (identifier) @variable)
(payload name: (identifier) @variable)
(parameter pattern: (identifier) @variable)
(function_type_parameter name: (identifier) @variable)
(lambda_parameter pattern: (identifier) @variable)
(sugar_parameter pattern: (identifier) @variable)
(successor_pattern predecessor: (identifier) @variable)
(list_pattern (identifier) @variable)
(packed_pattern (identifier) @variable)

; Paths: the last segment of a call head is a function, and a capitalized name is a type by the library's convention — the language itself has no lexical rule for it — in every position, so the `Eq` of `Eq/subst` reads as the `Eq` of `Eq(a, b)`. Lowercase leading segments stay `@variable`, as Zed's own Rust query leaves them.
(path (identifier) @variable)
(call function: (path (identifier) @function .))
(struct_literal type: (path (identifier) @type .))
(struct_pattern type: (path (identifier) @type .))
(struct_match_pattern type: (path (identifier) @type .))
((path (identifier) @type)
  (#match? @type "^\\p{Lu}"))

; A group's entries are names like a path's segments, under the same convention.
(use_entry name: (identifier) @variable)
((use_entry name: (identifier) @type)
  (#match? @type "^\\p{Lu}"))

; The implicit-slot mark, a keyword as the witness mark `use` above is.
"@" @keyword

[
  "->"
  "=>"
  "="
  ":"
  ";"
  "|"
  ".."
  "!"
] @operator

(binary operator: _ @operator)

[
  "("
  ")"
  "["
  "]"
  "{"
  "}"
  "0x["
  "/{"
  (use_glob)
] @punctuation.bracket

"," @punctuation.delimiter
