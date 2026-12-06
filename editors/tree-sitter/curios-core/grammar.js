// Curios/Core, the `.crsc` language: Core spelled in the program's words with nothing left to an elaborator (`curios-surface`'s README), mirrored from `curios-surface/src/parse/core_text.rs` and from what its dialect leaves of the program's parser. It extends the program's grammar, as the compiler reads both by one grammar under a dialect. What only Curios/Core writes is added: a decorator and the values its fields hold, a level, an intrinsic, a witness by its identity, a declaration by its absolute name, nominal declarations each under its own word in a group, and the type the entry states. What only a program writes is taken out, each rule that held it restated without it: an operator, a `!`, a guard, a later alternative, a match with no head, a text, a character or a list as a term, a spread, a label where a tuple, a literal or a projection is positional, a signature in the place of a function's type, a type left unstated, and a pattern that is no binder. Looser than the compiler where a highlighter would not notice, as the program's grammar is.

const curios = require("../curios/grammar");
const { IDENTIFIER, PRECEDENCE, commaList } = require("../common");

// A witness's name is one token: its module's path, `witness~`, and its identity — the concept and the key's heads, with its place where it is not the first at them, `/m/witness~/C(K)#1`, or its place alone, `/m/witness~3`.
const SEGMENT = IDENTIFIER.source;

// Nominal declarations of one kind joined by `and`, each written as `form` writes it, under the decorator before it and before the `and` that opens it.
const nominals = ($, form) =>
  seq(
    optional($.decorator),
    form,
    repeat(seq(optional($.decorator), "and", form)),
  );
const WITNESS = new RegExp(
  `/(${SEGMENT}/)*witness~([0-9]+|/${SEGMENT}(/${SEGMENT})*\\([^)]*\\)(#[0-9]+)?)`,
  "u",
);

// The words a field's label and a level are read by, each a name anywhere else: the lexer hands a word that is also a name as the word wherever the word may stand, so a name position takes each back as the name it is.
const LEVEL_WORDS = ["level", "levels", "constraints", "max"];

// A mark before a member: `@` for a hidden one, `use` for a witness.
const mark = () => optional(choice("@", "use"));

module.exports = grammar(curios, {
  name: "curios_core",

  // A lambda's binder is a word at its type here, so a sort word in parentheses is a term and no binder: the program's conflict between the two is none of this grammar's.
  conflicts: ($, previous) =>
    previous
      .filter((rules) => rules.map((rule) => rule.name).join() !== "sort,_name")
      .concat([
        [$.decorator_struct, $.tuple_type],
        // A head's `(…)` is its indices where an arrow follows, and otherwise the sort it lands in.
        [$.index, $.parenthesized],
        // A decorator after a member opens the group's next one where `and` follows it, and the next item or the entry where anything else does; an `and` there is the group's, never a path the entry begins with.
        [$.group],
        // A word before a brace names a variant where a labelled field follows the brace, and heads a structure's literal otherwise.
        [$.variant_value, $._path_head],
        // A parenthesized list of binders at their types is a function type's or a lambda's; the arrow after it decides.
        [$.function_type_parameter, $.lambda_parameter],
      ]),

  rules: {
    // Curios/Core spells a block wherever Core holds one, so a `let` chain is a term here, and a body is any term. No operator stands between two terms: Core applies the function an operator names.
    _term: ($) => choice($.let_term, $.function_type, $.lambda, $._applied),

    _body: ($) => $._term,

    _result_type: ($) => choice($.function_type, $._applied),

    // Items, then the term the text closes with and the type it states on the line beneath it.
    source_file: ($) => seq(repeat($._core_item), optional($.entry)),

    entry: ($) =>
      seq(field("body", $._term), optional(seq(":", field("type", $._term)))),

    _core_item: ($) => choice($.test_item, $.foreign_item, $.group),

    // Definitions joined by `and`, a later one by its name alone, closed by the `;` the last owes; or nominal declarations of one kind joined by `and`, each under its own word. A decorator stands before a member, and before the `and` that opens one.
    group: ($) =>
      choice(
        seq(
          optional($.decorator),
          "let",
          $.let_member,
          repeat(seq(optional($.decorator), "and", $.let_member)),
          ";",
        ),
        nominals($, $._induct_form),
        nominals($, $._struct_form),
        nominals($, $._concept_form),
      ),

    _induct_form: ($) => seq("induct", $.induct_body, "end"),

    _struct_form: ($) => seq("struct", $.struct_member),

    _concept_form: ($) => seq("concept", $.concept_member),

    test_item: ($, original) => seq(optional($.decorator), original),

    foreign_item: ($, original) => seq(optional($.decorator), original),

    // A declaration is named by its absolute path, a witness by its identity; a local `and` member keeps its word.
    _declared_name: ($) => choice($.path, $.witness_name, $._name),

    // The sort a head lands in, under its decorator, or a term between parentheses.
    _result_sort: ($) =>
      choice($.sort, seq($.decorator, $.sort), $.parenthesized),

    // A definition states its type and its value: a function is a lambda at a function type.
    _signature: ($) =>
      seq(":", field("type", $._term), "=", field("body", $._body)),

    // A local group's later member, its word under its binder's decorator.
    let_member: ($, original) => seq(optional($.decorator), original),

    local_member: ($) =>
      seq(
        optional($.decorator),
        field("name", $._declared_name),
        ":",
        field("type", $._term),
        "=",
        field("body", $._term),
      ),

    // A field under its label, its type stated as a type.
    _labelled_field: ($) =>
      seq(field("name", $._binder), ":", field("type", $._term)),

    // A `use` binder's word, where something reads it.
    concept_field: ($, original) =>
      choice(
        seq("use", field("name", $._binder), ":", field("type", $._term)),
        original,
      ),

    function_type_parameter: ($, original) =>
      choice(
        seq("use", field("name", $._binder), ":", field("type", $._term)),
        original,
      ),

    type_parameter: ($, original) =>
      choice(
        seq("use", field("name", $._binder), ":", field("type", $._term)),
        original,
      ),

    // A binder's word under the decorator stating the rest of the label Core keeps for it: where it sits among its declaration's written binders and whether it binds a proof, `#{written = 1, proof = true} h`.
    _binder: ($, original) => seq(optional($.decorator), original),

    // A lambda binds a word at a stated type under each mark: Core holds no pattern there and no type left to solve.
    lambda_parameter: ($) =>
      seq(mark(), field("pattern", $._binder), ":", field("type", $._term)),

    // A `let` binds one word at a stated type.
    let_binding: ($) =>
      seq(
        "let",
        field("pattern", $._binder),
        ":",
        field("type", $._term),
        "=",
        field("value", $._term),
        repeat(seq("and", alias($.local_member, $.let_member))),
        ";",
      ),

    // A match has a head, and each arm one pattern and no guard.
    match_term: ($) =>
      seq("match", field("scrutinee", $._term), repeat($.match_arm), "end"),

    match_arm: ($) =>
      seq(
        "|",
        field("pattern", $._match_pattern),
        "=>",
        field("body", $._body),
      ),

    // What a dispatch is keyed on: a constructor, a truth value, a numeral or the successor of one, a run, or a key no numeral spells, written as the value it is, a byte's `#Byte(65)`; and a binder, which fails nowhere.
    _match_pattern: ($) =>
      choice(
        $.constructor_pattern,
        $.boolean,
        $.successor_pattern,
        $.number,
        $.list_pattern,
        $.packed_pattern,
        $.parenthesized_match_pattern,
        $.intrinsic_pattern,
        $._binder,
      ),

    // A pattern nests no other: a payload and a run's element are each a binder.
    constructor_argument: ($) => seq(optional("@"), $._binder),

    _run: ($) =>
      seq(
        $._binder,
        repeat(seq(",", $._binder)),
        optional(seq(",", "..", field("rest", $._binder))),
        optional(","),
      ),

    intrinsic_pattern: ($) => seq($.intrinsic, "(", commaList($.number), ")"),

    _applied: ($) => choice($._atom, $.call, $.projection, $.decorated),

    // A call's argument under its mark, and what an intrinsic takes beside a term.
    argument: ($) =>
      choice(
        seq(mark(), $._term),
        $.decorator_struct,
        $.value_list,
        $.root,
        $.string,
        $.block_string,
        $.variant_value,
      ),

    // A field is read by its position.
    projection: ($) =>
      prec.left(
        PRECEDENCE.suffix,
        seq(
          field("value", $._applied),
          token.immediate("."),
          field("field", alias(token.immediate(/[0-9]+/), $.field_identifier)),
        ),
      ),

    _atom: ($) =>
      choice(
        $.match_term,
        $.struct_literal,
        $.path,
        $.sort,
        $.boolean,
        $.number,
        $.packed_literal,
        $.tuple_type,
        $.unit,
        $.tuple,
        $.parenthesized,
        $.intrinsic,
        $.witness_name,
      ),

    // A literal's fields and a tuple's stand in their order, each a term, and a literal spreads no other.
    struct_literal: ($) =>
      seq(
        field("type", $.path),
        optional(field("arguments", $.arguments)),
        "{",
        commaList($.struct_entry),
        "}",
      ),

    struct_entry: ($) => $._term,

    tuple_field: ($) => $._term,

    packed_literal: ($) => seq("0x[", commaList($._term), "]"),

    // A decorator states the fields of the node its operand builds, so a call's arguments are its operand's, not a node of their own: the operand reads on through every suffix. It is `_` where the node is a variable no binder of the text binds, and `?` where it is a metavariable.
    decorated: ($) =>
      prec.right(
        seq($.decorator, field("operand", choice($.held, $.goal, $._applied))),
      ),

    decorator: ($) => seq("#{", commaList($.decorator_field), "}"),

    // `label = value`. A field that holds levels reads them by their own grammar, which no term shares: `level` one, `levels` a list of them, and `constraints` a list of inequalities between two.
    decorator_field: ($) =>
      choice(
        seq(
          field("name", alias("level", $.identifier)),
          "=",
          field("value", $.level),
        ),
        seq(
          field("name", alias("levels", $.identifier)),
          "=",
          field("value", alias($._levels, $.value_list)),
        ),
        seq(
          field("name", alias("constraints", $.identifier)),
          "=",
          field("value", alias($._constraints, $.value_list)),
        ),
        seq(field("name", $.identifier), "=", field("value", $._value)),
      ),

    _levels: ($) => seq("[", commaList($.level), "]"),

    _constraints: ($) => seq("[", commaList($.constraint), "]"),

    // What a field holds and an intrinsic takes: a struct value, a list, the root module, a text, a variant holding fields, or a term.
    _value: ($) =>
      choice(
        $.decorator_struct,
        $.value_list,
        $.root,
        $.string,
        $.block_string,
        $.variant_value,
        $._term,
      ),

    value_list: ($) => seq("[", commaList($._value), "]"),

    // The root module, which a declaration's island or a nominal's module is where it stands at the top.
    root: (_) => "/",

    // A struct-valued field's value: the fields of it that differ from its template's.
    decorator_struct: ($) => seq("{", commaList($.decorator_field), "}"),

    // `Word { label = value, … }`, a variant holding fields: told from a structure's literal by the labelled field after its brace, which no literal of Curios/Core writes.
    variant_value: ($) =>
      seq(
        field("name", $.identifier),
        "{",
        $.decorator_field,
        repeat(seq(",", $.decorator_field)),
        optional(","),
        "}",
      ),

    // A level: its one part, or the `max` of several, `max(u, v + 1)`.
    level: ($) =>
      choice(
        $._level_part,
        seq(alias("max", $.maximum), "(", commaList($._level_part), ")"),
      ),

    // A constant, its numeral; or a head under its offset where it has one: a parameter by its letter, `u + 1`, or an unsolved level by its identity, `#{id = 4} ?`.
    _level_part: ($) =>
      choice(
        $.number,
        seq(
          choice($.identifier, seq($.decorator, $.goal)),
          optional(seq("+", $.number)),
        ),
      ),

    // `lower <= upper`, a constraint between two levels.
    constraint: ($) =>
      seq(field("lower", $.level), "<=", field("upper", $.level)),

    // `#` and a Core variant's name, `#NatType`; its operands are a call's arguments.
    intrinsic: (_) => token(seq("#", IDENTIFIER)),

    witness_name: (_) => WITNESS,

    _path_head: ($, original) =>
      choice(original, ...LEVEL_WORDS.map((word) => alias(word, $.identifier))),
  },
});
