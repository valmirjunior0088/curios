; Captures for the `curios_core` grammar in `editors/tree-sitter/curios-core`. Zed reads a language's queries from its own directory alone, so this file states its own: the program's captures of `curios/highlights.scm` for each node this grammar keeps, restated here and kept in step by hand, then Curios/Core's own forms beneath them, where a later pattern refines an earlier one. `cargo xtask tree-sitter test` compiles it against its grammar, so a renamed node cannot orphan a capture silently.

(comment) @comment
; A documentation comment is a comment the grammar reads like any other, opening with `---`.
((comment) @comment.doc
  (#match? @comment.doc "^---"))

; Keywords, including the contextual ones — the grammar only lexes `concept`, `test` and `and` as keywords in their positions. Curios/Core writes no `mod` and no `satisfy`: a module is a path's prefix, and a witness a definition named by its identity.
[
  "let"
  "and"
  "use"
  "pub"
  "end"
  "induct"
  "struct"
  "concept"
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
; A metavariable's place under its decorator, painted as a program's goal is.
(goal) @punctuation.goal
(held) @punctuation

; Definitions.
(let_member name: (identifier) @function)
(foreign_item name: (identifier) @function)
(test_item name: (identifier) @function)
(let_binding pattern: (identifier) @variable)
(induct_body name: (identifier) @type)
(struct_member name: (identifier) @type)
(concept_member name: (identifier) @type.interface)
(constructor name: (identifier) @constructor)
(constructor_pattern name: (identifier) @constructor)

; Fields and labels. `@variable.member` rather than `@property`, as the program's query has it.
(field_declaration name: (identifier) @variable.member)
(field_identifier) @variable.member
; A concept's field is a method, a function the concept's witnesses give.
(concept_field (field_declaration name: (identifier) @function.method))

; Binders. Plain `@variable` rather than `@variable.parameter`, as the program's query has it.
(type_parameter name: (identifier) @variable)
(index name: (identifier) @variable)
(payload name: (identifier) @variable)
(function_type_parameter name: (identifier) @variable)
(lambda_parameter pattern: (identifier) @variable)
(successor_pattern predecessor: (identifier) @variable)
(list_pattern (identifier) @variable)
(packed_pattern (identifier) @variable)

; Paths: the last segment of a call head is a function, and a capitalized name is a type by the library's convention, in every position.
(path (identifier) @variable)
(call function: (path (identifier) @function .))
(struct_literal type: (path (identifier) @type .))
((path (identifier) @type)
  (#match? @type "^\\p{Lu}"))

; The implicit-slot mark, a keyword as the witness mark `use` above is.
"@" @keyword

; `+` stands in a successor's pattern and a level's offset, and `<=` between a constraint's two levels: no operator stands between two terms.
[
  "->"
  "=>"
  "="
  ":"
  ";"
  "|"
  ".."
  "+"
  "<="
] @operator

[
  "("
  ")"
  "["
  "]"
  "{"
  "}"
  "0x["
] @punctuation.bracket

"," @punctuation.delimiter

; Curios/Core's own forms.

; A decorator states the fields of the node it decorates, as an attribute does, and a variant among its values is named by a word of the same vocabulary.
(decorator
  "#{" @attribute
  "}" @attribute)
(decorator_field name: (identifier) @attribute)
(variant_value name: (identifier) @attribute)
(intrinsic) @function.builtin
(witness_name) @constant
(root) @punctuation

; A level's parameter is a variable of its declaration, and `max` the one function a level applies.
(level (identifier) @variable)
(maximum) @function.builtin

; A declaration is named by its absolute path, its last segment the name it declares.
(let_member name: (path (identifier) @function .))
(foreign_item name: (path (identifier) @function .))
(test_item name: (path (identifier) @function .))
(induct_body name: (path (identifier) @type .))
(struct_member name: (path (identifier) @type .))
(concept_member name: (path (identifier) @type.interface .))
(concept_field name: (identifier) @variable)
