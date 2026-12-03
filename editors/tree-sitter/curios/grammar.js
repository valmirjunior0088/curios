// The surface grammar of `documentation/language.md`, mirrored from `curios-surface/src/parse/*.rs`. It exists for highlighting, so it is deliberately looser than the compiler where looseness costs nothing a highlighter would notice: it does not enforce whitespace around infix operators, the closed wire vocabulary of a `foreign` signature, a guard bind's refutability, or the default a match with no head closes with. Curios/Core's grammar, in `core/`, extends this one, as the compiler reads a program and Curios/Core by one grammar under a dialect.

const {
  IDENTIFIER,
  CONTEXTUAL_WORDS,
  SORT_WORDS,
  PRECEDENCE,
  commaList,
} = require("../common");

module.exports = grammar({
  name: "curios",

  word: ($) => $.identifier,

  // The four blanks the compiler takes, and a byte-order mark, which it takes at a file's head alone: an extra has no position to be held to.
  extras: ($) => [/[ \t\n\r]/, /\uFEFF/, $.comment],

  // A hook a dialect widens is written at its uses, so the program's own tables are those of the rule it stands for.
  inline: ($) => [$._declared_name, $._result_sort],

  conflicts: ($) => [
    [$.struct_literal, $.struct_pattern],
    // `()` in a parenthesized list is the unit value or the pattern of `{}`; the arrow after the list decides.
    [$.unit, $.tuple_pattern],
    [$.lambda_parameter, $.parenthesized_pattern],
    [$.lambda_parameter, $.pattern_field],
    [$.function_type_parameter, $.parenthesized],
    [$.function_type_parameter, $.tuple_field],
    [$.function_type_parameter, $._pattern],
    [$.let_member, $._binder],
    // `let name(` opens a function's parameters or a constructor's payloads; the `->` after the list decides.
    [$.let_member, $._held_constructor, $._binder],
    [$._held_constructor, $._binder],
    // `(name(p, …` opens a field's definition sugar or the constructor a lambda's parameter holds; what follows the list decides.
    [$.sugar_parameter, $._held_argument],
    // `satisfy(...)` starts either a witness telescope or a contextual function call; what follows the parentheses decides.
    [$.satisfy_item, $._path_head],
    // A sort word in parentheses may be a term or a lambda binder; the closing suffix decides.
    [$.sort, $._name],
    [$.path, $._name],
    // After a member, `pub` may begin the next item or the group's next `and` member; the parser forks and the second token decides.
    [$.struct_item],
    [$.concept_item],
    [$.satisfy_item],
    [$._atom, $.struct_literal],
  ],

  rules: {
    // An entrypoint is items then one final term, a body; a module file is items only.
    source_file: ($) => seq(repeat($._item), optional($._body)),

    // A comment opens with `-- `, with the space, or is a bare `--` ending its line, as the compiler reads it; `--glued` is not one, so a line the compiler refuses is not painted as a comment. A documentation comment opens with `--- ` or is a bare `---`.
    comment: (_) =>
      token(choice(seq("--- ", /.*/), "---", seq("-- ", /.*/), "--")),

    // ---- Items ----

    _item: ($) =>
      choice(
        $.let_item,
        $.mod_item,
        $.use_item,
        $.induct_item,
        $.struct_item,
        $.concept_item,
        $.satisfy_item,
        $.foreign_item,
        $.test_item,
      ),

    // An annotated top-level `let` is an item; an unannotated one is a local `let` opening the final term (`let_term`). The dynamic precedence settles the case both grammars accept — an annotated binding followed by a term — the way the compiler does, as an item.
    // One definition, or a `let f … and g …;` group; each member takes its own `pub`.
    let_item: ($) =>
      prec.dynamic(
        1,
        seq(
          optional("pub"),
          "let",
          $.let_member,
          repeat(seq(optional("pub"), "and", $.let_member)),
          ";",
        ),
      ),

    let_member: ($) => seq(field("name", $._declared_name), $._signature),

    // `(params) -> type => body` or `: type = body`: a top-level definition's body, which may be a chain.
    _signature: ($) =>
      choice(
        seq(
          field("parameters", $.parameters),
          "->",
          field("type", $._result_type),
          "=>",
          field("body", $._body),
        ),
        seq(":", field("type", $._term), "=", field("body", $._body)),
      ),

    // A member of a local group after the first: a function's body is a body, and a value is a term, as every local value is.
    local_member: ($) =>
      seq(
        field("name", $._declared_name),
        choice(
          seq(
            field("parameters", $.parameters),
            "->",
            field("type", $._result_type),
            "=>",
            field("body", $._body),
          ),
          seq(":", field("type", $._term), "=", field("body", $._term)),
        ),
      ),

    // A module whose body is a file ends at its name; a `{` after the name opens an inline body, as the compiler's parser commits to one there.
    mod_item: ($) =>
      prec.right(
        seq(
          optional("pub"),
          "mod",
          field("name", $._name),
          optional(seq("{", repeat($._item), "}")),
        ),
      ),

    use_item: ($) =>
      seq(
        optional("pub"),
        "use",
        optional(field("path", $.path)),
        choice($.use_group, $.use_glob),
      ),

    // `/{` and `/*` are single tokens: after a path, a lone `/` would be read as one more segment.
    use_group: ($) => seq("/{", commaList($.use_entry), "}"),

    use_glob: (_) => "/*",

    use_entry: ($) =>
      seq(optional(choice("mod", "let")), field("name", $._name)),

    induct_item: ($) =>
      seq(
        optional("pub"),
        "induct",
        $.induct_body,
        repeat(seq(optional("pub"), "and", $.induct_body)),
        "end",
      ),

    induct_body: ($) =>
      seq(
        field("name", $._declared_name),
        optional(field("parameters", $.type_parameters)),
        ":",
        $._arity,
        repeat($.constructor),
      ),

    type_parameters: ($) => seq("(", commaList($.type_parameter), ")"),

    // A named parameter, plain or `@`, or a `use` premise, which has no name.
    type_parameter: ($) =>
      choice(
        seq(
          optional("@"),
          field("name", $._binder),
          ":",
          field("type", $._term),
        ),
        seq("use", field("type", $._term)),
      ),

    // `(indices) -> Sort` or a bare `Sort`, each with its own representation `pub`.
    _arity: ($) =>
      choice(
        seq(
          "(",
          commaList($.index),
          ")",
          "->",
          optional("pub"),
          $._result_sort,
        ),
        seq(optional("pub"), $._result_sort),
      ),

    index: ($) =>
      choice(
        seq(field("name", $._binder), ":", field("type", $._term)),
        field("type", $._term),
      ),

    constructor: ($) =>
      seq(
        "|",
        field("name", $._name),
        "(",
        commaList($.payload),
        ")",
        optional(seq(":", "(", commaList($._term), ")")),
      ),

    // Plain, named or the type alone, or `@` under its name.
    payload: ($) =>
      choice(
        seq(
          optional("@"),
          field("name", $._binder),
          ":",
          field("type", $._term),
        ),
        field("type", $._term),
      ),

    // One structure, or a `struct A … and B …` group whose fields name one another; each member takes its own `pub`.
    struct_item: ($) =>
      seq(
        optional("pub"),
        "struct",
        $.struct_member,
        repeat(seq(optional("pub"), "and", $.struct_member)),
      ),

    struct_member: ($) =>
      seq(
        field("name", $._declared_name),
        optional(field("parameters", $.type_parameters)),
        ":",
        optional("pub"),
        $._result_sort,
        "{",
        // A structure's field is plain, or hidden under `@` with its name; a tuple type's takes no mark.
        commaList(
          choice(
            seq("@", alias($._labelled_field, $.field_declaration)),
            $.field_declaration,
          ),
        ),
        "}",
      ),

    // A tuple-type or struct field: a labelled one, or a bare type.
    field_declaration: ($) => choice($._labelled_field, field("type", $._term)),

    // A field under its label: `label: T`, or the signature sugar `label(params) -> T`.
    _labelled_field: ($) =>
      choice(
        seq(
          field("name", $._binder),
          field("parameters", $.function_type_parameters),
          "->",
          field("type", $._term),
        ),
        seq(field("name", $._binder), ":", field("type", $._term)),
      ),

    // One concept, or a `concept A … and B …` group whose method types name one another's dictionaries.
    concept_item: ($) =>
      seq(
        optional("pub"),
        "concept",
        $.concept_member,
        repeat(seq(optional("pub"), "and", $.concept_member)),
      ),

    concept_member: ($) =>
      seq(
        field("name", $._declared_name),
        optional(field("parameters", $.type_parameters)),
        ":",
        optional("pub"),
        $._result_sort,
        "{",
        commaList($.concept_field),
        "}",
      ),

    concept_field: ($) =>
      choice(seq("use", field("type", $._term)), $.field_declaration),

    // One witness, or a `satisfy C(A) { … } and D(B) { … }` group of witnesses that resolve through one another. A member's block holds its entries, or `..` alone — the derived form, whose body the compiler writes — and a group may mix the two. A written body holds implementation fields alone: a concept literal admits a `use <term>` fill for a superclass slot and a witness does not, since resolution fills it.
    satisfy_item: ($) =>
      seq("satisfy", $.satisfy_member, repeat(seq("and", $.satisfy_member))),

    satisfy_member: ($) =>
      seq(
        optional(seq(field("parameters", $.parameters), "->")),
        field("concept", $.path),
        optional(field("arguments", $.arguments)),
        "{",
        choice("..", commaList($.field_definition)),
        "}",
      ),

    // `label = value`, a term, or the definition sugar `label(params) => body`, a function's body.
    field_definition: ($) =>
      choice(
        seq(
          field("name", $._name),
          field("parameters", $.sugar_parameters),
          "=>",
          field("value", $._body),
        ),
        seq(field("name", $._name), "=", field("value", $._term)),
      ),

    sugar_parameters: ($) => seq("(", commaList($.sugar_parameter), ")"),

    sugar_parameter: ($) =>
      seq(
        optional(choice("@", "use")),
        field("pattern", $._pattern),
        optional(seq(":", field("type", $._term))),
      ),

    // A function with no body: the operand list follows the name as a definition's parameters do, with no colon, since a row's signature is not its type.
    foreign_item: ($) =>
      seq(
        optional("pub"),
        "foreign",
        field("name", $._declared_name),
        field("operands", $.function_type_parameters),
        "->",
        field("result", $._term),
        ";",
      ),

    // A test declaration: `test name => body;`. Never `pub`, and never parameterized — a claim about every instantiation is a `let` whose type states it, so there is no telescope here to hold.
    test_item: ($) =>
      seq(
        "test",
        field("name", $._declared_name),
        "=>",
        field("body", $._body),
        ";",
      ),

    // ---- Telescopes ----

    // A `let`/`satisfy` telescope: a `use` premise is its type, and a plain or `@` parameter a pattern with its type.
    parameters: ($) => seq("(", commaList($.parameter), ")"),

    parameter: ($) =>
      choice(
        seq("use", field("type", $._term)),
        seq(
          optional("@"),
          field("pattern", $._pattern),
          ":",
          field("type", $._term),
        ),
      ),

    function_type_parameters: ($) =>
      seq("(", commaList($.function_type_parameter), ")"),

    function_type_parameter: ($) =>
      choice(
        seq("use", field("type", $._term)),
        seq(
          optional("@"),
          field("name", $._binder),
          ":",
          field("type", $._term),
        ),
        field("type", $._term),
      ),

    lambda_parameters: ($) => seq("(", commaList($.lambda_parameter), ")"),

    lambda_parameter: ($) =>
      seq(
        optional(choice("@", "use")),
        field("pattern", $._pattern),
        optional(seq(":", field("type", $._term))),
      ),

    // ---- Terms ----

    // A `let` chain stands only as a body: a function's, a lambda's, an arm's, a test's or a top-level value's, a program's final term and a chain's own tail. Everywhere else a term is read, which opens with no `let`.
    _body: ($) => choice($.let_term, $._term),

    _term: ($) => choice($.function_type, $.lambda, $._infix),

    // A function's stated result, short of a lambda: the `=>` past it begins the body, so `-> (T) => …` reads `(T)` as the result.
    _result_type: ($) => choice($.function_type, $._infix),

    let_term: ($) => seq($.let_binding, field("body", $._body)),

    let_binding: ($) =>
      seq(
        "let",
        field("pattern", $._pattern),
        choice(
          // A local function: each parameter's type and the result optional, as a lambda's are, the stated function being the one that writes them all.
          seq(
            field("parameters", $.sugar_parameters),
            optional(seq("->", field("type", $._result_type))),
            "=>",
            field("value", $._body),
          ),
          seq(
            optional(seq(":", field("type", $._term))),
            "=",
            field("value", $._term),
          ),
        ),
        repeat(seq("and", alias($.local_member, $.let_member))),
        ";",
      ),

    // A match with no head is its arms' guards alone; its closing `| _ =>` is read as one more guard, which costs a highlighter nothing.
    match_term: ($) =>
      seq(
        "match",
        choice(
          seq(field("scrutinee", $._term), repeat($.match_arm)),
          repeat1($.guarded_arm),
        ),
        "end",
      ),

    // An arm's alternatives, each after its bar, share its guards and its body.
    match_arm: ($) =>
      seq(
        "|",
        field("pattern", $._match_pattern),
        repeat(seq("|", field("pattern", $._match_pattern))),
        repeat(seq(",", field("guard", $.guard))),
        "=>",
        field("body", $._body),
      ),

    guarded_arm: ($) =>
      seq(
        "|",
        field("guard", $.guard),
        repeat(seq(",", field("guard", $.guard))),
        "=>",
        field("body", $._body),
      ),

    // A bind's pattern is read as a term: every refutable pattern shape is also a term shape, and a highlighter has no need to tell them apart.
    guard: ($) =>
      seq(
        field("test", $._infix),
        optional(seq("=", field("value", $._infix))),
      ),

    // A function type's result is a type, never a lambda, so a `=>` past it ends the type: `-> (A) -> () => …` is a stated result and a body.
    function_type: ($) =>
      seq(
        field("parameters", $.function_type_parameters),
        "->",
        field("result", $._result_type),
      ),

    lambda: ($) =>
      seq(
        field("parameters", $.lambda_parameters),
        "=>",
        field("body", $._body),
      ),

    _infix: ($) => choice($.binary, $._applied),

    binary: ($) => {
      const table = [
        [PRECEDENCE.or, "||"],
        [PRECEDENCE.and, "&&"],
        [PRECEDENCE.compare, choice("==", "!=", "<", ">", "<=", ">=")],
        [PRECEDENCE.add, choice("+", "-")],
        [PRECEDENCE.multiply, choice("*", "/", "%")],
      ];

      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(
            precedence,
            seq(
              field("left", $._infix),
              field("operator", operator),
              field("right", $._infix),
            ),
          ),
        ),
      );
    },

    _applied: ($) => choice($._atom, $.call, $.projection, $.bang),

    call: ($) =>
      prec.left(
        PRECEDENCE.suffix,
        seq(field("function", $._applied), field("arguments", $.arguments)),
      ),

    arguments: ($) => seq("(", commaList($.argument), ")"),

    // Under a mark `_` holds the slot's place; a plain slot is always written.
    argument: ($) =>
      choice(
        seq(choice("@", "use"), $.held),
        seq(optional(choice("@", "use")), $._term),
      ),

    // A held place: `_` after a mark, a hidden member left to the elaborator.
    held: (_) => "_",

    projection: ($) =>
      prec.left(
        PRECEDENCE.suffix,
        seq(
          field("value", $._applied),
          token.immediate("."),
          field(
            "field",
            alias(
              token.immediate(choice(/[0-9]+/, IDENTIFIER)),
              $.field_identifier,
            ),
          ),
        ),
      ),

    bang: ($) =>
      prec.left(PRECEDENCE.suffix, seq(field("action", $._applied), "!")),

    // `match` is an atom because `end` closes it, so an operator or a suffix may follow one bare.
    _atom: ($) =>
      choice(
        $.match_term,
        $.goal,
        $.struct_literal,
        $.path,
        $.sort,
        $.boolean,
        $.number,
        $.character,
        $.block_string,
        $.string,
        $.packed_literal,
        $.list_literal,
        $.tuple_type,
        $.unit,
        $.tuple,
        $.parenthesized,
      ),

    goal: (_) => "?",

    sort: (_) => choice(...SORT_WORDS),

    boolean: (_) => choice("true", "false"),

    // A path is whitespace-free: the segments after the first are immediate tokens.
    path: ($) =>
      seq(
        choice(
          seq("/", alias(token.immediate(IDENTIFIER), $.identifier)),
          $._path_head,
        ),
        repeat(
          seq(
            token.immediate("/"),
            alias(token.immediate(IDENTIFIER), $.identifier),
          ),
        ),
      ),

    struct_literal: ($) =>
      seq(
        field("type", $.path),
        optional(field("arguments", $.arguments)),
        "{",
        commaList($.struct_entry),
        "}",
      ),

    // A `..base` spread, a `use` fill of a concept's superclass, or a field — plain, or a hidden one under `@`.
    struct_entry: ($) =>
      choice(
        $.spread,
        seq("use", choice($.held, $._term)),
        seq("@", $.held),
        seq(optional("@"), choice($.field_definition, $._term)),
      ),

    spread: ($) => seq("..", $._term),

    list_literal: ($) => seq("[", commaList(choice($.spread, $._term)), "]"),

    // The prefix is glued to the bracket: `0x[` is a single token, which no name or numeral begins.
    packed_literal: ($) =>
      seq("0x[", commaList(choice($.spread, $._term)), "]"),

    tuple_type: ($) => seq("{", commaList($.field_declaration), "}"),

    unit: (_) => seq("(", ")"),

    // A first field followed by a comma, or a single labeled field, is what makes a tuple rather than a parenthesized term.
    tuple: ($) =>
      seq(
        "(",
        choice(
          seq($.tuple_field, ",", commaList($.tuple_field)),
          $.field_definition,
        ),
        ")",
      ),

    tuple_field: ($) => choice($.field_definition, $._term),

    parenthesized: ($) => seq("(", $._term, ")"),

    // ---- Literals ----

    // The sign is glued to the digits: `-42` is one literal, `- 42` a subtraction. The float values no decimal spells take a required sign: `+inf.0`, `-inf.0`, `+nan.0`, `-nan.0`.
    number: (_) =>
      token(
        choice(
          /[+-](inf|nan)\.0/,
          /[+-]?[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?/,
          /[+-]?0x[0-9a-fA-F]+/,
          /[+-]?0b[01]+/,
          /[+-]?[0-9]+/,
        ),
      ),

    character: (_) =>
      token(
        seq("'", choice(/[^'\\]/, /\\[ntr\\']/, /\\u\{[0-9a-fA-F]+\}/), "'"),
      ),

    // An unrecognized escape stands for itself, so only the six recognized ones are named — the five one-letter ones and the braced Unicode scalar. Lexical precedence outranks match length, and both ranks below are load-bearing: the named escape outranks the catch-all, since a `\n` matches both at the same length and the catch-all won the tie, so no escape was ever named; and the plain content outranks the comment token, since a `--` inside a string is otherwise a comment running to the end of the line, which is what made every string spelling a long option a parse error.
    string: ($) =>
      seq(
        '"',
        repeat(
          choice(
            $.escape_sequence,
            token.immediate(prec(1, /[^"\\]+/)),
            token.immediate(/\\./),
          ),
        ),
        token.immediate('"'),
      ),

    // A block string literal: `"""` and a newline, the lines, a newline and `"""`. The opener outranks the one-line form's opener by length. A content run stops at a newline, so each line break is its own token and the closer is reached with nothing eaten past it; a mid-line `"""` outranks the quote token by length and closes, which is what the compiler refuses. Highlighting is all this serves, so the closer's own line is not checked here.
    block_string: ($) =>
      seq(
        token(seq('"""', /[ \t]*\n/)),
        repeat(
          choice(
            $.escape_sequence,
            token.immediate(prec(1, /[^"\\\n]+/)),
            token.immediate(/\\[^\n]/),
            token.immediate(/\\\n/),
            token.immediate(/""?/),
            token.immediate(/\n[ \t]*/),
          ),
        ),
        token.immediate('"""'),
      ),

    escape_sequence: (_) =>
      token.immediate(prec(1, choice(/\\[ntr\\"]/, /\\u\{[0-9a-fA-F]+\}/))),

    // ---- Irrefutable patterns ----

    _pattern: ($) =>
      choice(
        $._binder,
        $.tuple_pattern,
        $.struct_pattern,
        alias($._held_constructor, $.constructor_pattern),
        $.parenthesized_pattern,
      ),

    tuple_pattern: ($) =>
      seq(
        "(",
        optional(
          choice(
            seq($.pattern_field, ",", commaList($.pattern_field)),
            seq(field("name", $._name), "=", $._pattern),
          ),
        ),
        ")",
      ),

    pattern_field: ($) =>
      choice(seq(field("name", $._name), "=", $._pattern), $._pattern),

    // A hidden field under `@`, as a literal's entry is; a tuple's field takes no mark.
    struct_pattern: ($) =>
      seq(
        field("type", $.path),
        "{",
        commaList(seq(optional("@"), $.pattern_field)),
        "}",
      ),

    parenthesized_pattern: ($) => seq("(", $._pattern, ")"),

    // A constructor holding its value to its one case, as a match's lone arm does, read by a query as an arm's constructor is: its payloads are binder patterns, a hidden one under `@`.
    _held_constructor: ($) =>
      seq(
        field("name", $._name),
        "(",
        commaList(alias($._held_argument, $.constructor_argument)),
        ")",
      ),

    _held_argument: ($) => seq(optional("@"), $._pattern),

    // ---- Refutable patterns ----

    _match_pattern: ($) =>
      choice(
        $.constructor_pattern,
        $.boolean,
        $.character,
        $.string,
        $.block_string,
        $.successor_pattern,
        $.number,
        $.list_pattern,
        $.packed_pattern,
        $.tuple_match_pattern,
        $.struct_match_pattern,
        $.parenthesized_match_pattern,
        $._binder,
      ),

    constructor_pattern: ($) =>
      seq(field("name", $._name), "(", commaList($.constructor_argument), ")"),

    constructor_argument: ($) => seq(optional("@"), $._match_pattern),

    // `pred + 1`.
    successor_pattern: ($) =>
      seq(field("predecessor", $._binder), "+", $.number),

    // A run, written as the literal that builds the value: its elements, each a pattern, then an open run's rest.
    list_pattern: ($) => seq("[", optional($._run), "]"),

    packed_pattern: ($) => seq("0x[", optional($._run), "]"),

    _run: ($) =>
      seq(
        $._match_pattern,
        repeat(seq(",", $._match_pattern)),
        optional(seq(",", "..", field("rest", $._binder))),
        optional(","),
      ),

    tuple_match_pattern: ($) =>
      seq(
        "(",
        optional(
          choice(
            seq($.match_pattern_field, ",", commaList($.match_pattern_field)),
            seq(field("name", $._name), "=", $._match_pattern),
          ),
        ),
        ")",
      ),

    match_pattern_field: ($) =>
      choice(
        seq(field("name", $._name), "=", $._match_pattern),
        $._match_pattern,
      ),

    struct_match_pattern: ($) =>
      seq(
        field("type", $.path),
        "{",
        commaList(seq(optional("@"), $.match_pattern_field)),
        "}",
      ),

    parenthesized_match_pattern: ($) => seq("(", $._match_pattern, ")"),

    // Keyword extraction still takes a keyword token when an identifier is also viable. Alias it back in name positions; sorts remain sorts at a term's head.
    _name: ($) =>
      choice(
        $._path_head,
        ...SORT_WORDS.map((word) => alias(word, $.identifier)),
      ),

    // A name where a binder binds it, which Curios/Core's grammar writes under the decorator stating its label.
    _binder: ($) => $._name,

    // The name a declaration states, and the sort a declaration's type lands in: a program's are a name and a sort word, and Curios/Core's grammar widens each.
    _declared_name: ($) => $._name,

    _result_sort: ($) => $.sort,

    _path_head: ($) =>
      choice(
        $.identifier,
        ...CONTEXTUAL_WORDS.map((word) => alias(word, $.identifier)),
      ),

    identifier: (_) => IDENTIFIER,
  },
});
