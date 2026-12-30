# Language

This is Curios, the language a `.crs` file is written in: each form, what it means, and what is refused. Where the compiler and this document disagree, one of them is wrong, and whichever it is, that is a bug worth reporting.

A `.crs` file is a sequence of top-level items. A program closes with one final term, the description it performs; a module is items alone. Everything below is an item, a term, or a part of one.

Every `crs` example is a whole program or module that `curios check` has nothing to say about and `curios format` leaves as it is, which `curios/src/tests/reference.rs` holds. A `text` example shows a form on its own. The examples name declarations from `/std`, the standard library every program may name, whose source under `curios-prelude-build/std/` is the largest body of Curios there is.

- [Lexical structure](#lexical-structure)
- [Literals](#literals)
- [Sorts and types](#sorts-and-types)
- [Expressions](#expressions)
- [Operators](#operators)
- [Sequencing and effects](#sequencing-and-effects)
- [Pattern matching](#pattern-matching)
- [Declarations and modules](#declarations-and-modules)
- [Recursion](#recursion)
- [Inductive declarations](#inductive-declarations)
- [Structure declarations](#structure-declarations)
- [Concepts and witnesses](#concepts-and-witnesses)
- [Foreign declarations](#foreign-declarations)
- [Equality and proofs](#equality-and-proofs)
- [Quick reference](#quick-reference)

## Lexical structure

### Whitespace and comments

Spaces, tabs, newlines and carriage returns separate tokens and mean nothing else. Some operators need whitespace around them ([Operators](#operators)).

A byte-order mark at the head of a file is passed over. No other character that prints as nothing or as a blank may stand outside a literal or a comment: a control character; white space other than the space, a no-break space among it; a character Unicode calls default-ignorable, such as a zero-width space or joiner or a direction override; and a byte-order mark past the head. A report spells such a character by its code point, `U+00A0`. Inside a literal it stands as written.

A line comment begins with `-- `, two dashes and a space, and runs to the end of the line; a bare `--` that ends its line is an empty comment. There are no block comments. `--` glued to what follows it is refused, except as the `---` of a documentation comment.

```crs
-- A complete line comment.
let greeting = "hello\n"; -- A trailing comment.
/std/print(greeting)
```

A documentation comment begins with `--- `, or is a bare `---`, an empty line of prose. It is syntax rather than a comment: it documents the declaration after it. Consecutive `---` lines are one block, which stands before a `def`, an `induct`, a `struct`, a `concept`, a `satisfy`, a `foreign` or a `mod`, or before a constructor, a field or a method inside one. Blank lines and plain comments between a block and its declaration do not matter. The block above a `mod` documents the module it declares.

A block takes lines of its own, so `---` cannot follow code. A block before anything not listed above is refused, `use` and `test` included, and so are a second block before one declaration and `---` glued to what follows it, `----` included.

```crs
use /std/{Nat}

--- Twice the input.
---
--- Never overflows, since `Nat` is unbounded.
pub def double(n: Nat) -> Nat =>
    n + n;
```

Every comma-separated list — parameters, arguments, tuple and structure fields, list entries, import groups — takes one trailing comma before its closing bracket. A comma alone is no empty list.

### Identifiers

An identifier is a non-empty run of alphanumeric characters and `_` whose first is alphabetic or `_`: a character is alphabetic where the Unicode Character Database the toolchain pins calls it `Alphabetic`, and alphanumeric where it is alphabetic or a number, of the general category `Nd`, `Nl` or `No` ([`curios-unicode`](../curios-unicode/README.md)). A word that begins with a digit is a number wherever a term stands, so it is no name: `let 5 = 3;` is refused.

A declaration whose name begins with `_` is kept unused on purpose: [`curios check`](usage.md#check) never reports it, and what it reads counts as used. `_` alone is no name: it stands where a binder would and binds nothing, and `@_` is its implicit form, for a slot nothing reads. So nothing is declared by it, no constructor and no method among them, and no field is labelled with it. A binder has no kept form: a binder with any other name is reported where nothing reads it, whatever it begins with.

These words are reserved, and no name may be one, whether a declaration's, a constructor's, a binder's, a field's label or a path segment:

| Declaration and expression words | Literal words |
| --- | --- |
| `def`, `let`, `match`, `mod`, `use`, `pub`, `end`, `induct`, `struct`, `foreign` | `true`, `false` |

`concept`, `satisfy` and `test` are contextual: each is a word only where the grammar uses it, and an ordinary identifier elsewhere. `Type`, `Prop` and `Sort` are sorts where they stand as terms, so no binder may be one, which nothing could read; a path segment or a field's label may still be one.

### Paths

A path is one or more identifiers separated by `/`. A leading `/` anchors it at the compilation root, where the declarations of a program, or of a file checked as a module of its own, stand, and every other unit is mounted, a package's library under its name ([Subjects](usage.md#subjects)). A program's own `def`, `struct` or `foreign` may bear a unit's name: beside a dependency `json`, `/json(x)` is the program's and `/json/parse(x)` the library's.

A path without the leading `/` is relative to the module it is written in: its head is a declaration of that module or a name the module imports. Another unit is neither, so `/std`, a dependency and, from an executable, the package's own library are reached by the slash alone, at a program's top level as in any module: `/std/print`, or `print` past a `use /std/{print}`. Enclosing modules are not searched, so an ancestor's declaration is written absolute or imported, as the report of a missing name says.

```text
Nat                 -- a declaration or import of this module
Option/some         -- member of Option
/std/List           -- absolute name
/std/Nat/lt         -- absolute name through a nested module
```

A path is whitespace-free: each `/` touches both of its neighbours. An infix operator needs whitespace on both sides, so `a/b` is always the path, `a / b` always the division, and `a/ b` and `a /b` are neither.

A unit reaches the prefixes it declares a dependency on, and `/std`, and no others. A package declares its dependencies in [its manifest](usage.md#the-manifest), and a dependency's own dependencies are compiled but not reachable. A name under an undeclared prefix is refused where it is written, saying the prefix was not declared.

`/sys` is the compiler's own root, which only the standard library may name. It holds the intrinsic types and their operations, the propositions a bound is stated in, `Option`, the codes a host's replies are read by, and the Unicode tables `/std/Char` reads; the host's own operations are `foreign` declarations of `/std`. A program naming it is refused as for any name that does not resolve, with the path that carries what it reached for: `Nat` is `/std/Nat`.

The forms the language spells with symbols dispatch through ordinary `/std` declarations: `+` through `/std/ops/Add`, a numeral at a type parameter through `/std/ops/Number`, `!` through `/std/ops/Monad`, and `test` through `/std/Test`.

## Literals

### Numeric literals

An integer literal is decimal, hexadecimal after `0x`, or binary after `0b`. Nothing separates its digits: `1_000` is refused. A sign, `-` or `+`, touches the digits.

```text
0
42
0xFF
0b1010
-7
+3
```

A numeral takes its type from where it stands: `Nat`, `Int`, `Byte`, `Bool` or `Flt`. A `-` rules out `Nat`, `Byte` and `Bool`, and a `+` rules out none of the five. `Byte` is taken only where a `Byte` is expected, from `0` through `255`, and `Bool` only where a `Bool` is expected, `0` or `1`. Where nothing gives it a type, a numeral is `Nat`, or `Int` when it is written with either sign.

At any other type, a numeral written without a sign is a call of `/std/ops/Number`'s `number` on the natural it spells, where the type has a witness of the concept, and is refused where it has none. `Number` is sealed and its witnesses are `Nat`'s and `Int`'s, so the type such a numeral stands at is a parameter under the premise `use Number(A)`: a function over `A` writes its `0` and its `1` at `A`. A numeral written with a sign is refused there.

```crs
use /std/ops/{Add, Number}

pub def successor(@A: Type, use Add(A), use Number(A), a: A) -> A =>
    a + 1;
```

`-42` is one literal. `- 42` is none: between two operands it is a subtraction, and with no operand before it it is refused. The space is load-bearing.

A `-` leads a numeral past zero: a signed numeral is the integer its sign and digits spell, and an integer has no negative zero, so `-0` is no numeral in any radix. The zero of an `Int` is `+0`, and a float's negative zero is the decimal `-0.0`.

A floating-point literal has a decimal point with at least one digit on each side, and may have a sign and an `e` or `E` exponent. Its type is `Flt`.

```text
5.0
-0.5
1.0e9
```

Neither `5.` nor `.5` is a literal: each is refused, naming the spelling that is. A decimal too large for `Flt` is refused rather than rounded to an infinity.

The values no decimal spells have literals of their own, each with a required sign: `+inf.0` and `-inf.0` are the infinities, `+nan.0` is the default quiet NaN, and `-nan.0` is that NaN with its sign set. Without a sign, `inf.0` is field `0` of a binder named `inf`. Every other NaN has no literal: `Flt/of_le_bytes` builds it from its bytes, which is how a report spells one. Why: [A literal is realized by its expected type](design/surface/a-literal-is-realized-by-its-expected-type.md).

```text
+inf.0
-inf.0
+nan.0
```

### Character and string literals

A character literal holds one Unicode scalar value or one escape. Like a numeral, it takes its type from where it stands: a `Char`, certified by proof, where nothing pins it, and its code point where a `Nat`, a `Byte` or an `Int` is expected. A `Byte` refuses a code point past `255`, and neither `Bool` nor `Flt` takes a character. `Char` excludes the surrogates and everything past `U+10FFFF`. `Char/to_nat` converts a value whose type is already fixed. In a `match`, a character literal is a dispatch case of a `Char`, a `Nat` or a `Byte` ([Character and string dispatch](#character-and-string-dispatch), [Number patterns](#number-patterns)).

```text
'c'
'\n'
'\''
```

Character escapes are `\n`, `\t`, `\r`, `\\`, `\'`, and `\u{…}`, which names a Unicode scalar value in one to six hexadecimal digits: `'\u{301}'` is the combining acute accent, which no keyboard types on its own. A surrogate, a value past `U+10FFFF`, a malformed brace and any other escape are refused.

A string literal has type `Str`.

```text
"hello"
"first\nsecond"
```

String escapes are `\n`, `\t`, `\r`, `\\`, `\"`, and `\u{…}` as in a character literal. Any other backslash stands for itself, with the character after it: `"\%"` is the two characters `\%`, and so is `"\u"`. A malformed `\u{…}` is refused. A string literal is not a format string.

A block string spans lines. It opens with `"""` and a newline, blanks allowed between the two, and closes with a newline, optional blanks and `"""`. Its value is the lines between, joined by newlines, with no newline before the first or after the last. A line of it ends at a newline or at a carriage return and a newline, and either counts as one newline.

```crs
use /std/{Str}

pub def page: Str =
    """
    <ul>
        <li>one</li>
    </ul>
    """;
```

The leading whitespace that the closing line and every non-blank line share is removed from each, so a block reads at the indentation of the code around it, and a line indented further keeps the difference. A line of whitespace alone becomes empty and counts toward no prefix. Trailing whitespace is stripped from each line, so `\u{20}` keeps a space at a line's end. The escapes are a one-line string's, read after the stripping, and a backslash before a newline joins the two lines. A `"` inside stands for itself, and three in a row are written `\"""`. The value above is `"<ul>\n    <li>one</li>\n</ul>"`.

A one-line string literal holds no raw newline; one that does is refused, naming the block form.

### Boolean literals

`true` and `false` have type `Bool`.

### List literals

A list literal builds a `List(T)`. Its entries are elements and spreads: a spread `..xs` inserts every element of `xs` where it stands. Spreads may stand anywhere and repeat, and every element and spread agrees on `T`. `List/concat(a, b)` is `[..a, ..b]` as a function, for where one is handed on.

```text
[]
[1, 2, 3]
[head, ..middle, tail]
```

A non-empty literal may infer `T` from its elements. An empty one takes its type from where it stands, such as an annotation:

```crs
use /std/{List, Nat}

pub def empty: List(Nat) =
    [];
```

Written as a pattern, a list literal is a [run](#list-case-split).

### Packed literals

A packed literal builds `Bytes`. It is a [list literal](#list-literals) with the prefix `0x` glued to its bracket, `0x[…]`; a bare `[…]` is a `List`.

An entry is a term giving one `Byte`, or a spread `..b` giving a whole `Bytes`. A constant entry is a [numeral](#numeric-literals) from `0` through `255` in any radix, or a [character literal](#character-and-string-literals) whose code point fits a byte: `0x['H', 'i']`. The first entry written is the first byte.

```text
0x[]                -- empty Bytes
0x[0x48, 0x69]
```

```text
0x[head, ..tail]
0x[0x48, ..suffix, 0x00]
0x[..header.bytes]
0x[..make_bytes(n)]
0x[..prefix, b]
0x[pick(flag, a, b)]
```

`0x[h, ..t]` puts `h` before `t`, and `0x[..acc, b]` appends `b` to `acc`; neither has another spelling.

Only the `0x` and the `[` are glued, and the prefix is the literal's alone: a [hexadecimal numeral](#numeric-literals) takes a digit after its `0x`, and no name begins with a digit. Inside the brackets a packed literal reads as a list literal does: whitespace is free, one trailing comma is taken, and an entry is any term. Written as a pattern, it is a run under `0x[` ([Packed case split](#packed-case-split)).

## Sorts and types

### Sorts

`Type` is the sort of computational types, and `Prop` the sort of proof-irrelevant propositions. Each written `Type`, `Prop` or `Sort` stands at a level the compiler infers, and no syntax writes a level. A `def` stands at a level of its own at each use, and a `let` at one for all of them: after `let id(@A: Type, x: A) -> A => x;`, `id(id)` is refused, and it is accepted where `id` is a `def`.

`Sort` is a sort the declaration leaves to each caller: `Prop` at a use that hands it a proposition, and `Type` at one that hands it a type. It is written in the signature of a `def`, an `induct` or a `struct`, and a use states it by inference, as it states a level. It is refused in a body, a local definition, a `concept` or a `satisfy`, and as the sort of an `induct` or a `struct` after its `:`, which is `Type` or `Prop`.

```crs
use /std/{Eq}

pub def keep(@A: Sort, a: A) -> A =>
    a;

pub induct Maybe(A: Sort): pub Type
| some(A)
| none()
end

pub def carry(@A: Type, @x: A, @y: A, P: (A) -> Sort, p: Eq()(x, y), v: P(x)) -> P(y) =>
    match p | refl() => v end;
```

Why: [`Prop` is strict, proof-irrelevant, and definitionally K](design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md), [A universe level is implicit, cumulative, and settles by where it stands](design/theory/a-universe-level-is-implicit-cumulative-and-settles-by-where-it-stands.md) and [A declaration leaves a sort to its caller](design/theory/a-declaration-leaves-a-sort-to-its-caller.md).

### Function types

A function type is a parenthesized parameter list, `->` and its result. The list may be empty: `() -> T` is a function of no parameters, called `f()`.

A parameter is plain, implicit (`@`) or a witness (`use`), and its type follows the mark. A plain parameter is written `name: type`, or as its type alone. An implicit one is written with its name, `@name: type`. `_` holds the place of a name nothing reads, `_: type` and `@_: type`. A witness parameter is its type alone, `use Show(A)`: a witness is never named.

```text
(Nat) -> Nat
(x: Nat, y: Nat) -> Nat
(@A: Type, x: A) -> A
(n: Nat, @_: Holds(0 < n)) -> Nat
(@A: Type, use Show(A), value: A) -> Str
```

A parameter's type and the result may name the parameters before it.

Every telescope is written this way: a function type, the parameters of a `def`, a `let` or a `satisfy`, a constructor's payload and a declaration's type parameters. `use _`, which states no type, is refused in each. A definition and a declaration name their plain and `@` parameters.

### Tuple types

A tuple type is a field telescope in braces. A field's type may name the fields before it, and `{}` is the unit type.

```text
{Nat, Bool}
{fst: Nat, snd: Bool}
{value: A, proof: Valid(value)}
{}
```

A tuple type's labels are part of it: `{Nat, Bool}`, `{a: Nat, b: Bool}` and `{x: Nat, y: Bool}` are three types, and no value of one is a value of another. A function type's parameter names carry no such weight.

A labeled field whose type is a function may be written as a signature, so

```text
{run(input: Bytes) -> Io(Nat)}
```

is

```text
{run: (input: Bytes) -> Io(Nat)}
```

## Expressions

### Unit and tuples

`()` is the unit value, and `{}` its type.

A tuple value is its fields in parentheses:

```text
(1, true)
(left = 1, right = true)
()
```

A tuple of one field takes its comma, `(x,)` and `(only = 1,)` alike, since `(x)` is `x` in parentheses.

A tuple literal is read against its expected type's labels, position by position, and its fields are never reordered. It writes each label once, as a tuple type does. An unlabeled literal takes the expected labels, so `(1, true)` is a `{a: Nat, b: Bool}` where one is expected. A labeled literal is refused where the expected label at a position differs or is missing. With no expected type — an unannotated `let`, a projection's head — a literal has the labels it wrote: `(a = 1, b = true)` is a `{a: Nat, b: Bool}`, `(1, true)` is a `{Nat, Bool}`, and no later annotation relabels either.

A labeled tuple is projected by position or by label: `z.0` and `z.a` name one field. A labeled field may be written as a function definition:

```text
(base = 3, bump(x) => x + 1)
```

### Names, calls, and projections

A path names a value. A call follows it with its arguments in parentheses:

```text
f(x)
Map/get(map, key)
```

An argument is written with the mark of the parameter it fills:

- `value` fills an explicit parameter;
- `@value` fills an implicit one;
- `use value` fills a witness parameter.

Every explicit parameter is written, in order. Between two of them, the hidden arguments are written in the order of their parameters, from the first, and the rest may be left out. `@_` and `use _` hold a hidden parameter's place and leave it to the compiler, which is how a later one is written alone.

```text
f(@Nat, x)
join(@_, use custom_show, values)
```

Against `join(@A: Type, use Show(A), values: List(A))`, `join(values)`, `join(@Nat, values)` and `join(@_, use custom_show, values)` are each accepted. `join(use custom_show, values)` is refused, since the hidden parameters before `values` open with `@A`, and so is `join(values, use custom_show)`, which writes the witness after the argument it comes before. The same rule matches a [lambda](#lambdas)'s binders and a constructor pattern's payloads to their slots. A [structure literal](#structure-literals) writes its fields by label instead.

An omitted implicit argument is inferred, from every part of its call and within the statement it stands in. Where the type of a parameter and the type of its argument each write a call of one function, an operator among them, it is what the argument's call holds in its place. A function over types is picked where several would do: the `M` of `M(A)`, met with a `State(S, Nat)`, is the function a witness the call asks for is declared at; where none says, it is the one that takes the last argument, `(A: Type) => State(S, A)`, and the rest of the call is held to it. A concept over two functions says each by itself where it has a superclass over it alone, as `Monad/Lift(M, N)` has `use Monad(M)`; otherwise one is read off the other, which the statement has to give: `let xs: List(Nat) = Into/into(v);`. Two parts of a call that give it two values refuse the call, and one that nothing gives is its author's to write. Why: [A term is one where conversion says so](design/arithmetic/a-term-is-one-where-conversion-says-so.md), [Concepts resolve with global coherence](design/surface/concepts-resolve-with-global-coherence.md) and [`curios-elab`](../curios-elab/README.md#postponement-is-a-parked-obligation-never-a-raw-substitution).

An omitted implicit whose type is a proposition, a bound, is filled where the proposition equates a value with itself or reduces to `True`, and otherwise proved from the facts in scope ([Bounds from the facts in scope](#bounds-from-the-facts-in-scope)). An omitted witness is resolved ([Concepts resolve with global coherence](design/surface/concepts-resolve-with-global-coherence.md)).

A call fills one parameter list: the one its head's type opens with. A function whose result is a function is called once per list: `def f(T: Type) -> (Nat) -> Type` is called `f(T)(n)`, and an indexed family `Stack(T)(n)`. A list of hidden parameters alone is no exception: its call carries its `@` and `use` arguments, or none, before the next list's call, as in `Eq()(x, y)` and `Eq(@Nat)(x, y)`, and the bare name is the function it names, never its empty call. Why: [A call fills one parameter group](design/theory/a-call-fills-one-parameter-group.md).

A projection names a field by position or by label:

```text
pair.0
pair.fst
configuration.network.port
```

A position counts the plain fields. A hidden field, a concept's superclass field, takes no position, so on a concept value `.0` is its first method.

Calls, projections and postfix [`!`](#postfix-) chain.

### Lambdas

A lambda is a parameter list, `=>` and a body.

```text
(x) => x
(x: Nat) => x + 1
(f, value) => f(value)
```

A parameter is a binder, or an [irrefutable pattern](#irrefutable-binder-patterns): a tuple, a structure or a constructor. Its type is written where neither its context nor its body gives it: `let f = (n) => Nat/to_str(n);` needs none. A numeral in the body, or the first call, may settle it, so a function meant for another type states it.

A lambda's parameters are a telescope, as a function type's are: an annotation may name the parameters before it, including the names an earlier pattern binds. An earlier parameter shadows a module's binding of the same name in a later annotation, as it does in the body.

```text
(s: A, t: A, q: Eq()(s, t)) => proof(q)
((lo, hi), q: Eq()(lo, hi)) => lo
```

A parameter carries the mark of the slot it binds: an unmarked binder binds an explicit slot, `@name` an implicit one, and `use _` holds a witness slot's place. A witness has no binder, and a lambda never states a witness's type, which its expected function type states. A lambda with no expected function type has no `use` parameter: a function that declares one is a `def`, or a `let` with a telescope. After `@` comes a binder and never a type, so an implicit slot nothing reads is `@_`, or `@_: T` to state its type; where a bound in the body is proved from it, `curios check` asks for a name, though the body never writes it (`used-wildcard`, [the lints](usage.md#check)).

```text
(@A, value) => value
(@A, use _, value) => Show/show(value)
```

A hidden binder the body does not name may be left out: it is inserted from the expected function type. The binders meet their slots as a call's arguments meet parameters. A plain binder binds the next explicit slot and never a hidden one, and the hidden binders written before it bind the hidden slots before it, from the first. Against `(@A: Type, use Show(A), value: A) -> Str`, `(value) => …`, `(@A, value) => …` and `(@A, use _, value) => …` are each accepted. `(use _, value) => …` is not, since the hidden slots open with `@A`, and neither is `(A, show, value) => …`, where `A` binds the one explicit slot and the rest are surplus.

### `let` bindings

A `let` binds a value in the term after its `;`. It stands in a body and in a [guard](#guards), and declares nothing: what a module declares is written [`def`](#top-level-definitions).

```crs
use /std/{Nat}

pub def sum: Nat =
    let x = 2;
    let y: Nat = 3;
    x + y;
```

A local function may be written with its parameters and its result type, as a declared one is:

```crs
use /std/{Nat}

pub def five: Nat =
    let increment(n: Nat) -> Nat => n + 1;
    increment(4);
```

The parameters of a `def`, a `let` or a `satisfy` are a signature, written as a [function type](#function-types)'s, except that a plain or `@` parameter always has a binder: a name, `_`, or an [irrefutable pattern](#irrefutable-binder-patterns), whose names the body alone reads. One nothing reads, neither the body nor a proof the compiler writes for it, is `_: type`: `def positive(n: Nat, @_: Holds(0 < n)) -> Nat => n;` asks its caller for the bound and uses it nowhere. One that only such a proof reads may be `_` too, but `curios check` asks for a name, `@above: Holds(0 < n)` ([the lints](usage.md#check)). A witness parameter is `use Concept(args)`. A field written `label(params) => body` inside a tuple, a structure or a witness binds as a [lambda](#lambdas) does: a name or a [pattern](#irrefutable-binder-patterns), marked `@` or not, its annotation optional, or `use _`.

A binder may be an irrefutable tuple, structure or constructor pattern:

```crs
use /std/{Nat}

pub struct Point: pub Type {
    x: Nat,
    y: Nat,
}

pub def sum(pair: {Nat, Nat}, point: Point) -> Nat =>
    let (a, b) = pair;
    let Point { x, y } = point;
    a + b + x + y;
```

A binding is named only by what follows it, so a `let` whose value or type writes the name it binds is refused, whether or not something outside the block has that name: `let n: Nat = n + 1;` is, where a language that shadows would read an outer `n`. A function of a block that is to call itself is a declaration instead ([Recursion](#recursion)).

### Irrefutable binder patterns

The binders of a `let`, a lambda and a function's parameters take nested tuple, structure and constructor patterns.

```crs
use /std/{Nat}

pub struct Point: pub Type {
    loc: {Nat, Nat},
    color: Nat,
}

pub def total(value: {Nat, {Nat, Nat}}, point: Point) -> Nat =>
    let (a, (_, b)) = value;
    let Point { loc = (x, y), color } = point;
    a + b + x + y + color;
```

Such a pattern projects, and matches nothing at run time. A structure pattern names the structure its binder is; a head naming another structure, or nothing, is refused. A tuple pattern writes every field of its tuple, `_` for one it does not read: `(a, b)` takes apart a pair, and a triple is refused. A label it writes is the tuple's at that position, as a literal's is, and one that differs is refused; one arm may write labels another leaves out. A pattern of one field takes its comma as the literal does, `(a,)` and `(only = a,)`. `()`, which writes none, is the pattern of `{}`, as `()` is its value: `let () = print("hi")!;`. Where nothing else says what type is taken apart, a pattern of one type says it, `()` that it is `{}`, and the pattern of a structure of no parameter that it is that structure: `let () = Proc/exit(3)!;`.

A structure pattern writes its fields by label, as its literal does, and may leave any of them out, whatever another arm writes: it reads a value its literal builds whole.

- A field is written `label = pattern`, and `label` alone is `label = label`, which binds the field to its own name: `Point { color }` reads `color`. `_` is a pattern and never a label, so `Point { _ }` is refused.
- A structure whose one plain field has no label is read by a pattern alone, `Meters { n }`.
- A hidden field is written under its mark, as a literal's entry is: `@label = pattern`, or `@label` alone. A hidden field's label written with no mark is refused. Over `struct Batch: Type { @len: Nat, items: List/Sized(Nat, len) }`, `Batch { @len = n, items }` and `Batch { @len, items }` bind both.
- The fields written keep their declared order, the hidden ones among the plain, and one written out of it is refused.
- A pattern over a concept value writes its methods alone; a superclass field has no binder.

Parentheses group a pattern without changing it: `((x, y))` is `(x, y)`.

A constructor pattern `tag(p, …)` holds its value to that one case, as a match's lone arm does: its payloads bind, an index the case solves refines what follows, and a value whose type has another case, which neither the facts in scope nor the value itself rules out, is refused as a match missing that arm is, naming the case. It is written where a match of one arm would be:

```crs
use /std/{Eq}

pub def symmetric(@A: Type, @x: A, @y: A, p: Eq()(x, y)) -> Eq()(y, x) =>
    let refl() = p;
    Eq/refl();
```

A `let` written `let name(…) =` holds its value to the case `name`, and one written `let name(…) => …` defines a function, its body after `=>` as a lambda's and an arm's are: the arrow tells the two apart. A local function may leave out its result, and then any of its parameters' types, as a lambda does: `let increment(n) => n + 1;`. One that writes its result writes every parameter's type, and a `def` states them all.

A pattern that can fail belongs to `match`.

### Written goals

`?` is a goal, a blank you leave where you would like the compiler's opinion: it infers what it can, reports the scope, the expected type and the candidate fits it found, and fails the compilation. A goal written as a type, `let y: ? = e`, reports the type of `e`.

```text
def compose(@A: Type, @B: Type, @C: Type, f: (B) -> C, g: (A) -> B) -> (A) -> C =>
    ?;
compose
```

No program with a goal compiles. The other declarations are still checked in the same run, each reporting its own goals and refusals: they read a definition that holds a goal as a name of its type, bound to nothing, so a term that would unfold it stays stuck, and a mismatch such a term is refused by names the definition. A goal in a definition's own type, or in a type, a concept or a witness, leaves no type to read the declaration by, so what reads it waits until the goal is filled.

### Whole-term forms and operand positions

A `let`, a lambda and a function type are whole-term forms: a body or a tail extends to the end of the term around it. There is no ascription `term: type`: a `:` annotation stands only at a binder and a signature.

A `let` chain stands only as a body: a function's, a lambda's, a `match` arm's, a test's or a top-level value's, a program's final term, and the tail of another chain. Anywhere else — a `let`'s value, an argument, a list element, a field's value, a scrutinee, an operand, between parentheses — it is refused, so a value is never a chain, and a value that sequences is a function, `def name() -> T => …;`, called where its value is needed. Why: [Bang sequencing is governed by the region's type](design/surface/bang-sequencing-is-governed-by-the-regions-type.md).

An infix operand is an atom — a literal, a name, a sort (`Type`, `Prop` or `Sort`), a tuple, a tuple type, a structure literal, a goal, a `match`, or a term in parentheses — followed by any chain of calls, projections and postfix `!`. A `match`, headed or not, is an atom because `end` closes it. A whole-term form is no operand until it is put in parentheses.

```text
1 + match flag | true => 1 | false => 0 end
match chosen | left() => f | right() => g end(x)
1 + ((x: Nat) => x * x)(2)
```

A position that takes a whole term needs no parentheses: a call's argument, a list element, a field's value, a scrutinee and an arm's body, a `let` chain standing only in the last.

## Operators

Every infix operator needs whitespace on both sides. `&&` and `||` associate to the right, `a && b && c` being `a && (b && c)`, and every other to the left. So where `rest` is defined as `b && c`, `a && rest` is that chain, and where `start` is defined as `a && b`, `start && c` is not: it is `(a && b) && c`.

| Precedence | Operators | Concept dispatch |
| --- | --- | --- |
| 1, loosest | `\|\|` | `Or`, save at `Bool` |
| 2 | `&&` | `And`, save at `Bool` |
| 3 | `==`, `!=`, `<`, `>`, `<=`, `>=` | `Eql`, `Cmp` |
| 4 | `+`, `-` | `Add`, `Sub` |
| 5, tightest | `*`, `/`, `%` | `Mul`, `Div`, `Rem` |

An operator is a call of its concept's method, resolved as any witness is, intrinsic operands included; `&&` and `||` at `Bool` alone are not. `/std` declares the witnesses for the intrinsic types and for some of its own, and a `satisfy` declares one for any other type. Both operands have one type. `+`, `-`, `*`, `/`, `%`, `&&` and `||` answer that type, and `==`, `!=`, `<`, `>`, `<=` and `>=` answer `Bool`.

`==` is `Eql`'s method `eql`, and `a != b` is `Bool/not(a == b)`: a witness states equality once, so the two never disagree. A witness of `Eql` proves nothing of its answer. That it is equality is a witness of `Eql/Lawful`, a concept over the `Eql` it is of with two laws: `eq`, that two values `==` holds equal are one, and `refl`, that a value is `==` to itself. A signature that rests on the laws takes both, `use Eql(A), use Eql/Lawful(A)`, and each has a [derived witness](#derived-witnesses).

`<` and `<=` are `Cmp`'s methods `lt` and `le`, and `a > b` and `a >= b` are `b < a` and `b <= a`, their operands computed in the order they are written. `Ord` holds `ord` beside an `Eql` and a `Cmp` as its superclasses, and none of the three proves anything of what it computes. That an order is a total one is a witness of `Ord/Lawful`, a concept over the `Ord` it is of, which holds the laws of that order's `Eql` and five of its own: `flips`, that `ord` answers the flipped answer with its operands swapped; `trans`, that it carries across a middle value; `eq`, that two values it answers `eq` at are one; and `is_lt` and `is_le`, that `<` and `<=` are what `ord` answers. A signature that rests on the laws takes both, `use Ord(A), use Ord/Lawful(A)`, as `List/sort` does, and each has a [derived witness](#derived-witnesses).

`Flt`'s `==`, `!=`, `<`, `<=`, `>` and `>=` are IEEE's: a NaN fails all but `!=`, itself included, and `+0.0` and `-0.0` are `==`. They are no equality and no total order, so `Flt` has `Eql` and `Cmp` and neither their laws nor an `Ord`: a sort of floats names its order, `List/sort_by(xs, Flt/ord)`, and a float's bit pattern is compared by `Flt/identical`.

`+`, `*` and `-` prove nothing of what they compute either, and no concept states what they hold of one another: what a lawful `+` is differs from one carrier to the next, `Duration` having `+` and no `*` and `Flt`'s `+` not being associative. At `Nat` and `Int` it is stated by lemmas of each operation's subject, as `Nat/add/comm` states that `+` commutes, and a bound a program omits is proved from the facts in scope ([Bounds from the facts in scope](#bounds-from-the-facts-in-scope)).

At `Bool`, `a && b` is `match a | true => b | false => false end`, and `a || b` is `match a | true => true | false => b end`. So the right side runs only where the left leaves the answer open, and it knows what the left came to:

```crs
use /std/{Bool, List, Nat}

pub def is_three(xs: List(Nat), i: Nat) -> Bool =>
    i < List/length(xs) && List/get(xs, i) == 3;
```

The left side knows nothing of the right, so `List/get(xs, i) == 3 && i < List/length(xs)` is refused. A right side holds no `!`, as a guard holds none: its action would run ahead of the whole, whatever the left came to. That is so at every type, also where both sides are read, since where an action stands is settled before a type is known: `mask && Parse/bytes/byte()!` is written `let byte = Parse/bytes/byte()!; mask && byte`. Bound ahead it always runs; at `Bool`, one to run only where the left side leaves the answer open goes in an arm, `match ready | true => ask() | false => Io/pure(false) end`. The type is read off what is expected or off the left side. Where neither has said it, as in `let both = (a) => a && kept(a, prove());`, the operator is the call it is at every other type, of `And/and` or `Or/or`, and its right side is always computed and knows nothing of `a`: write `(a: Bool) =>`. Where the left side is known to be a `Bool` as it is read, each is that match, so a premise `use And(Bool)` answers a call of `And/and` and no `&&`. Why: [Syntax forms are closed, semantics extend by witness](design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md).

`/` and `%` take an implicit proof of the precondition their concept declares, `Ok(divisor)`: on `Nat`, `Nat/NonZero(b)`, which is `Holds(b != 0)`, filled as any omitted bound is ([Bounds from the facts in scope](#bounds-from-the-facts-in-scope)).

Why: [A bound is stated in a decided proposition and discharged by reduction](design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md).

## Sequencing and effects

### Postfix `!`

`action!` sequences: each one is a call of `/std/ops/Monad/bind(action, continuation)` in the monad of its region.

```crs
use /std/{Nat, Byte, Bytes, Parse}

pub def parser() -> Parse(Bytes, Nat) =>
    let a = Parse/bytes/byte()!;
    let b = Parse/bytes/byte()!;
    Parse/pure(Byte/to_nat(a) + Byte/to_nat(b));
```

Several in one statement run in the order they are written.

A `!` stands in a function's body, at any depth there: a declared function's, a local function's, a lambda's or a witness method's, and a test's body and a program's final term, each a function of none the runner calls. A top-level value and a witness's value hold none, and a `!` there is refused: a value that sequences is a function of none, called where its description is needed. The type of the body it stands in is to be known, from the function's result type or from where a lambda stands: `let f = (s: Str) => print(s)!;` states none, and is refused.

A `match` arm keeps a region of its own, a guard holds no `!` ([Guards](#guards)) and neither does what stands after `&&` or `||` ([Operators](#operators)), and a `let`'s value, which is a term and never a chain ([Whole-term forms and operand positions](#whole-term-forms-and-operand-positions)), shares the region around it; no `let !` header or `end` marks a region. Why: [Bang sequencing is governed by the region's type](design/surface/bang-sequencing-is-governed-by-the-regions-type.md).

An action of another monad than its region's is lifted through the `Monad/Lift` witness declared for that pair, and refused where none is ([Lifting between monads](#lifting-between-monads)).

`!=` is an operator, never a `!` followed by `=`.

### Host effects and `Io`

Every operation that touches the host — writing to a handle, reading a clock, calling a `foreign` function, exiting — answers an `Io(T)`: a description of a computation that yields a `T`, not the `T`, which only a program's final term performs ([Declarations and modules](#declarations-and-modules)). A host operation that can fail answers an `Io/Try(E, A)`, which answers an `A` or fails with an `E`, `Io/Try(Io/Error, Bytes)` for `File/read_all`, and `!` sequences it in an `Io/Try` region. Why: [Effects are descriptions, and the carrier has no eliminator](design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md).

```crs
use /std/{File, Path, Bytes, Io}

pub def contents() -> Io/Try(Io/Error, Bytes) =>
    Io/Try/scope((s) =>
        let f = File/open(s, Path/of_str("notes.txt"), File/Mode/read())!;
        let r = Io/Reader/new(f)!;
        let text = Io/Reader/rest(r)!;
        let () = Io/close(f)!;
        Io/Try/pure(text));
```

`Io/scope`, and `Io/Try/scope` where the body may fail, run a body with a scope, a value the body hands to whatever it opens or starts. `File/open(s, ..)` opens a file into `s`, `Io/spawn(s, child)` runs `child` beside the body, and `Io/defer(s, release)` leaves `release` for the end, answering it as a value that `Io/release` runs before then, as `Io/close(f)` closes a file early. When the body answers, a child still running is cancelled where it waits and one that has not started never starts; a body that needs its children ends with `Io/join_all(s)`. Then the releases that have not run do, the latest first, which is what closes every file, connection and child opened into `s`, whether the body answered, failed or was cancelled, and is told nothing of which; a run that traps runs no release. A release that has begun runs to its end, and an `Io/timeout` that passes meanwhile waits for it, so one that may wait for good is given a timeout of its own. A connection is closed with nothing said to its peer, so whoever wrote a message ends it first, by `Io/finish`.

A scope and what it holds are plain values. One used after the scope has ended is over: the file answers `closed`, and the join of a child that never answered `none`. Why: [A wait is a suspension, and only the host waits](design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md).

### Lifting between monads

`/std/ops/Monad/Lift(M, N)` is the embedding of monad `M` in monad `N`: one method, `Monad/lift`, which takes an `M(A)` to an `N(A)`, with the `Monad` witnesses of both as superclasses, so no embedding between non-monads can be declared. As for any witness, one `Monad/Lift` witness at most stands for each ordered pair of monads in a program, so which embedding runs is a fact of the program, not of a call.

For a monad `Job` that wraps a description, with its `Monad` witness, the embedding of `Io` is one line, and with it declared an `Io` action sequences in a `Job` region, the `!` inserting the lift:

```crs
use /std/{Io, print}
use /std/ops/{Monad}

pub struct Job(A: Type): pub Type {
    Io(A),
}

satisfy Monad(Job) {
    pure(a) => Job { Io/pure(a) },
    bind(job, next) => Job { Io/bind(job.0, (a) => next(a).0) },
}

satisfy Monad/Lift(Io, Job) {
    lift(action) => Job { action },
}

pub def job() -> Job({}) =>
    let () = print("hello\n")!;
    Monad/pure(());
```

`Monad/lift(action)` names the same embedding, its target monad read from where it stands. An action that names no monad of its own, a `Monad/pure` by itself, is one of the monad it is embedded into, as it is one of its region's under a `!`: in a written `Monad/lift`, and in a function that takes its action, or a handler of one, through a `use Monad/Lift(N, M)`. Nothing else in the declaration may name its monad, it may go into no other embedding, and the monad it goes into must have an embedding in itself, as `Io` and `Test` have; otherwise the monad is written, `Monad/lift(@Io, action)`. A lift is inserted only where `!` is written: an action of another monad anywhere else, a region's tail or an argument, is written `Monad/lift(action)`.

Embeddings never chain: with `Monad/Lift(Io, Job)` declared, and one from `Job` to a third monad, an action of `Io` sequences in a region of the third only where an embedding of `Io` in it is declared too. Why: [A fallible operation returns `Try`, and `!` lifts along declared edges](design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md).

## Pattern matching

### Match shell

A `match` has a scrutinee, an arm `| pattern => body` for each case — or for several, written as [alternatives](#alternatives) — and a closing `end`. Its result is the type expected where it stands or, where nothing expects one, as in a `let` with no type, the one type its arms answer. A match writes no result type of its own. Why: [An arm is checked in a context specialized by index inversion](design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md).

An arm may be left out where its constructor's indices cannot meet the scrutinee's: a match over a `Stack(T)(n + 1)` needs no `empty()` arm, and one over a type with no constructors, `match contradiction end`, writes no arm at all. That no value stands inside itself rules out no arm by itself: over `h: Eq()(c, Chain/link(c))`, `link` being a constructor of `Chain` that takes one, `match h end` is refused, and `match Eq/cong(length, h) end` is whole, `length` being a function that answers one more at `link(c)` than at `c`. A number and a list need no such function: `Eq()(n, n + 1)` and `Eq()(l, [1, ..l])` leave no arm. An arm may also be left out where the facts in scope rule its case out, as they would prove a bound ([Bounds from the facts in scope](#bounds-from-the-facts-in-scope)): over `r: List/Sized(Nat, 3)`, `match r.list | [a, b, c] => a + b + c end` needs no arm for a list of any other length; what the type of the value matched says of its indices is such a fact in each arm, so over a `Stack(T)(List/length(xs))` the arm `push(@n, …)` knows that `List/length(xs)` is `n + 1`; and under `Holds(n < 3)`, `match n | 0 => … | 1 => … | 2 => … end` needs none for the naturals past `2`. A guard around the match rules out a case at which it computes to something else: under `match 0 < n | true`, `match n | k + 1 => … end` needs no `0` arm, and under `match Option/is_some(o) | true`, `match o | some(x) => … end` needs no `none()`. So may every arm but one where the value is already known to be at that one's case: by a match around it on the same term, by how the value is written, or by what it computes to: `match 1 < 2 | true => … end` is whole, and so is `let some(y) = wrap(n);` where `wrap(n)` comes to `some(n)`. What the value holds is to be a name, a literal other than a list with elements, or a constructor with no payload, which the arm's names stand for. Over `some(half(n))`, written in the match or in the `let` it is on, every arm is written, or `let y = half(n);` stands in place of the match, since the match is what computes `half(n)` once. Over a call that answers such a value, `wrap(half(n))`, the match stands, `half(n)` is computed once, and the facts rule the `none()` arm out: `match wrap(half(n)) | some(y) => y end` is whole. In the `false` arm of `match 1 < n`, a second `match 1 < n` needs no `true` arm, and is its `false` arm; in the `some(x)` arm of `match o`, `let some(y) = o;` names the `x` again; and after `let o = some(n);` it names the `n`. An arm that a match around it or the way the value is written rules out may be written all the same, and answers what its match does where it stands ([why](design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)): in the `k + 1` arm of `match n`, the `0` arm of a second `match n | 0 => … | j + 1 => …` is typed with `n` at `k + 1`, so a list of no elements does not answer there for one of `n`. A match by literals, `| 0 => … | 5 => … | _ => …`, knows no `k + 1`, and its `0` arm is typed there with `n` at `0`. So is the `0` arm of a match on `half(n) + 1`, with that number at `0`, where the `none()` arm of one on `some(half(n))` answers what its match does. One that only what the value computes to rules out answers for its own case. A match left with one arm whose body reads nothing its case states decides nothing, as the second `match 1 < n` does, which `unused-case` reports ([`curios check`](usage.md#check)). Where the facts in scope contradict each other elsewhere, `prove(@False)` is the contradiction to match on. An arm written for a case that only a guard rules out may find no such proof, since the guard computes there: leave it out.

### Inductive patterns

An inductive pattern names a constructor and gives a pattern for each plain payload.

```crs
use /std/{Nat, Option}

pub def or_zero(option: Option(Nat)) -> Nat =>
    match option | some(value) => value | none() => 0 end;
```

A constructor is named bare, in the namespace of the scrutinee's type: `Option/some(n)` is refused as a pattern. A pattern is written as the call that builds the value: each plain payload takes a pattern, in order, and an implicit (`@`) payload is left out, or written under `@` before the plain payload it precedes, where the arm names it. Two arms of one constructor may write different hidden payloads. A pattern takes no witness payload, so `use` is refused in one.

```crs
use /std/{Nat}

pub induct Vector(T: Type): (length: Nat) -> pub Type
| nil(): (0)
| cons(@length: Nat, head: T, tail: Vector(T)(length)): (length + 1)
end

pub def head_or(@n: Nat, vector: Vector(Nat)(n), fallback: Nat) -> Nat =>
    match vector | nil() => fallback | cons(head, _) => head end;

pub def length(@T: Type, @n: Nat, vector: Vector(T)(n)) -> Nat =>
    match vector | nil() => 0 | cons(@length, _, _) => length + 1 end;
```

A pattern nests inside a constructor's, a tuple's or a structure's field and in a run's element ([List case split](#list-case-split)), and parentheses group one. A successor's predecessor and an open run's rest are binders, so `[a, ..[b, ..t]]` is written `[a, b, ..t]`. Why: [Patterns are compiled where their types are known](design/surface/patterns-are-compiled-where-their-types-are-known.md).

```crs
use /std/{List, Nat, Option}

pub def first_or_zero(value: Option(List(Nat))) -> Nat =>
    match value
    | some([head, ..tail]) => head + List/length(tail)
    | some([]) => 0
    | none() => 0
    end;
```

### Tuple and structure patterns

A tuple pattern `(p, q)` and a structure pattern `Point { x, y = q }` take a value apart field by field, each field a pattern of its own, written as the [irrefutable binder patterns](#irrefutable-binder-patterns) of a `let` are. A structure pattern names the structure its scrutinee is.

A tuple written as the scrutinee, `match (left, right)`, is matched column by column, from the left, each of its values a scrutinee of its own. Each value is computed before an arm is taken, as a `let`'s is, so a call that has to wait for another value is written in a match of the arm's own: a function `g` whose body is `match (n, g(n - 1)) | (0, _) => 1 | (_, m) => m + 1 end` never ends, `g` running at `0` too.

```crs
use /std/{Nat, Option}

pub def sum(left: Option(Nat), right: Option(Nat)) -> Nat =>
    match (left, right)
    | (some(x), some(y)) => x + y
    | (some(x), none()) => x
    | (none(), _) => 0
    end;
```

### Boolean match

A `Bool` match has a `true` arm and a `false` arm in either order, or one of them followed by the `_` or the name of [The arm that cannot fail](#the-arm-that-cannot-fail).

```crs
use /std/{Bool, Str}

pub def answer(condition: Bool) -> Str =>
    match condition | true => "yes" | false => "no" end;
```

### Number patterns

A `Nat` is taken apart by its literals, its successors and a binder. A literal is the successors it builds over zero, and a successor arm binds a predecessor before a `+` and a step of one or more: `p + 2` takes the value apart two successors deep, so `p` is the value less two. The `+` takes whitespace on both sides, as an operator does: `pred+1` is no successor pattern. A step of none is refused too: `p + 0` would be the binder `p`, and is written `p`.

```crs
use /std/{Nat}

pub def induction(P: (Nat) -> Type, base: P(0), step: (k: Nat, P(k)) -> P(k + 1), n: Nat) -> P(n) =>
    match n
    | 0 => base
    | predecessor + 1 => step(predecessor, induction(P, base, step, predecessor))
    end;
```

Literals and successor arms meet as every pattern does ([Binders beside patterns](#binders-beside-patterns)): a literal a successor arm takes is an exception written before it, as `7` is in `| 0 => … | 1 => … | 7 => … | p + 2 => …`, and a value a step leaves below it is another arm's, so `| 0 => … | p + 2 => …` leaves `1` to no arm and is refused. An arm that writes a binder takes every other value, and knows its value is none of the literals written before it. A match whose only literal is `0` is a case split: its arm that writes a binder is the successor's, so `| 0 => … | _ => …` is `| 0 => … | _ + 1 => …`.

```crs
use /std/{Nat, Str}

pub def name(tag: Nat) -> Str =>
    match tag | 0 => "first" | 1 => "second" | _ => "otherwise" end;
```

A literal is any natural, written whole, as a numeral or as a character literal, which matches its scalar value.

A numeral pattern takes its type from its column as a [numeral](#numeric-literals) does from where it stands, so a `Bool` is taken apart by `0` and `1` as well as by `false` and `true`. A numeral pattern written with a sign is an `Int`'s, which no `Nat`, `Byte` or `Bool` takes: `| +1 =>` is refused where `| 1 =>` is taken.

An `Int` is dispatched on its keys, each written with its sign, beside an arm that writes a binder, which takes every other value and knows its value is none of the keys. A numeral without a sign and a character are no `Int`'s key, and are refused naming the key a reader means: `| 1 =>` as `+1`, and `| 'a' =>` as `+97`. With no arm past the keys, the value named as matched by none is the key of least magnitude no arm writes, the nonnegative first.

```crs
use /std/{Int, Str}

pub def classify(i: Int) -> Str =>
    match i | -1 => "minus one" | +0 => "zero" | _ => "otherwise" end;
```

A `Byte` is dispatched on its values, each a numeral from `0` through `255` or a character whose code point fits a byte, as a [packed literal](#packed-literals)'s constant entries are, beside an arm that writes a binder. Each arm knows the byte it took and the arm past the keys knows the byte is none of them, as an `Int`'s do. Its `0` is a literal like any other, and a byte takes no successor pattern.

```crs
use /std/{Byte, Nat}

pub def class(b: Byte) -> Nat =>
    match b | 0 => 0 | '\n' => 1 | _ => 2 end;
```

### Character and string dispatch

A `Char` is dispatched on character literals and a `Str` on string literals, beside an arm that writes a binder, which takes every other value.

```crs
use /std/{Char, Nat, Str}

pub def spacing(c: Char) -> Nat =>
    match c | ' ' | '\t' => 0 | '\n' => 1 | _ => 2 end;

pub def command(name: Str) -> Nat =>
    match name | "build" => 0 | "test" => 1 | _ => 2 end;
```

A character matches by its code point and a string by its bytes, a one-line and a block string alike, so a string pattern stands wherever a pattern does: `| some("--help") =>`, `| ["run", ..rest] =>`. A `Char` takes no numeral, and a `Str` no packed run.

A floating-point literal is no pattern: a pattern tests a value's identity, which tells `+0.0` from `-0.0` and one NaN from another, and IEEE's `==` tells neither, so a [guard](#guards) tests a float by the comparison meant: IEEE equality, `| x, x == 1.5 =>`, or the same bit pattern, `Flt/identical`.

### List case split

A list pattern is a run, written as the [list literal](#list-literals) that builds the value: `[]`, `[a, b]` for a list of exactly those elements, and `[a, b, ..rest]` for a list they begin. Each element is a pattern at the element's type. The rest stands last, after one element at least, and is a name or `_`.

```crs
use /std/{List, Nat, Option}

pub def sum(values: List(Nat)) -> Nat =>
    match values | [] => 0 | [head, ..tail] => head + sum(tail) end;

pub def last(values: List(Nat)) -> Option(Nat) =>
    match values
    | [] => Option/none()
    | [only] => Option/some(only)
    | [_, ..rest] => last(rest)
    end;

pub def present(values: List(Option(Nat))) -> List(Nat) =>
    match values
    | [] => []
    | [none(), ..rest] => present(rest)
    | [some(value), ..rest] => [value, ..present(rest)]
    end;
```

A run takes its elements from the front, so a rest written before an element is refused.

### Packed case split

A `Bytes` pattern is a [run](#list-case-split) under the bracket `0x[`, as the [packed literal](#packed-literals) is, with every rule of a list's, each element a pattern at `Byte`, a byte's literals among them ([Number patterns](#number-patterns)).

```crs
use /std/{Byte, Bytes, Nat}

pub def total(bytes: Bytes) -> Nat =>
    match bytes
    | 0x[] => 0
    | 0x[head, ..tail] => Byte/to_nat(head) + total(tail)
    end;

pub def first_or_zero(bytes: Bytes) -> Byte =>
    match bytes | 0x[] => 0 | 0x[head, .._] => head end;

pub def second_or_zero(bytes: Bytes) -> Nat =>
    match bytes | 0x[_, second, .._] => Byte/to_nat(second) | _ => 0 end;

pub def escapes(bytes: Bytes) -> Nat =>
    match bytes
    | 0x[] => 0
    | 0x['%', _, _, ..rest] => 1 + escapes(rest)
    | 0x[_, ..rest] => escapes(rest)
    end;
```

### Binders beside patterns

A binder — a name or `_` — may stand wherever a pattern may, beside the patterns other arms write in its place.

```crs
use /std/{Nat, Option}

pub def inner_or(value: Option(Option(Nat))) -> Nat =>
    match value
    | some(some(inner)) => inner
    | some(_) => 0
    | none() => 1
    end;
```

Arms have no priority: the order they are written in never changes what a match means. Two arms may match one value only where the first written is a case of the other, so a general arm stands after its exceptions, as `some(_)` stands after `some(some(inner))`. A binder the arms before it leave one case to be reached at is that case's arm and rests on what the case states, as a pattern written there would: beside `| true =>`, `| c =>` knows `c` is `false`, and beside `| 0 =>` a binder is the successor's; beside `| [] =>` it is a list that is not empty, and beside `| none() =>` a `some`. One still reached at several cases rests on none of them, and so does one over a family with indices, whose value keeps the type it was declared at. Three refusals hold the rule, each naming a value as the pattern that matches it, with `_` wherever no case was read:

- two arms that match one value, neither a case of the other: `(true, _)` and `(_, true)` meet at `(true, true)`;
- an arm no value reaches: one written after an arm it is a case of, and a final `_` after arms that cover every case already;
- a value no arm matches, which neither the facts in scope nor the matched value itself rules out: `(some(_), none())`, beneath it the facts read where it stands, then up to two more cases no arm matches and how many more no arm names.

Why: [Patterns are compiled where their types are known](design/surface/patterns-are-compiled-where-their-types-are-known.md).

### Alternatives

An arm may write several patterns before its `=>`, each after a bar of its own, and is taken by a value any of them matches.

```crs
use /std/{Bool, Char}

pub def is_space(c: Char) -> Bool =>
    match Char/to_nat(c)
    | ' ' | '\t' | '\n' | '\r' => true
    | _ => false
    end;
```

Every alternative binds the same names, and the body reads each as the alternative that matched binds it. A name may stand at a different place in each alternative, and its type may differ. A name one alternative binds and another does not is refused.

```crs
use /std/{Result, Str}

pub def said(r: Result(Str, Str)) -> Str =>
    match r | success(text) | failure(text) => text end;
```

The alternatives of one arm match no value in common: an alternative that is a case of another is refused, and two that meet are refused, naming the value they share, so `(true, _) | (_, true)` is written `(true, _) | (false, true)`. Against the other arms, each alternative is held to the rules of [Binders beside patterns](#binders-beside-patterns).

An arm's body is typed and compiled once for each of its alternatives, each time under that alternative's case, so a proof that holds case by case is written once. Arms nested in one another multiply: a body under three arms of four alternatives each is typed sixty-four times. A long body that does not need to know which alternative matched is written as a function ahead of the match, and the arm calls it.

Alternatives stand at the top of an arm, and no pattern holds them: `some('a' | 'b')` is written `some('a') | some('b')`.

### Guards

An arm may write guards after its patterns, each after a comma: a `Bool` term, which passes where it is `true`, or `let pattern = term`, which passes where the term's value matches the pattern. An arm is taken by a value its pattern matches where every guard passes. Its guards run from the left, each only where the ones before it passed, and the names a bind guard binds are in scope in the guards after it and in the body. The value matched is computed before any guard runs, each value of a tuple written in place among them.

```crs
use /std/{Nat, Option}

pub def size(value: Option(Nat)) -> Nat =>
    match value
    | some(n), n > 9 => 2
    | some(n), n != 0, 100 / n > 20 => 1
    | _ => 0
    end;
```

Where a guard fails, the value goes on to the arms after it, in the order they are written, and a value only guarded arms reach is a value no arm matches, unless the facts in scope, a lone condition's failure among them, rule it out. The arms after a guarded one know that its guard failed only where the guard is one condition by itself: after `| some(n), n == 0 =>`, `100 / n` needs no proof under the next `some(n)`. After several guards, `| some(n), n < 5, n == 0 =>`, or a `let` that missed, they know nothing of it. Guards never order patterns: two arms whose patterns meet are held to the rules of [Binders beside patterns](#binders-beside-patterns) as they would be with no guard.

`let pattern = term` is one form in a guard and in a body. A body's pattern matches every value: a case its value's type has beside it is one the facts in scope or the value itself rules out ([Irrefutable binder patterns](#irrefutable-binder-patterns)). A guard's can fail: one that matches every value of its type, a name, fields of names, or the one constructor the type or its indices allow, is refused as an `irrefutable pattern`, a binding with no case to test being a `let` of the arm's body. The type alone is asked there, so `let some(x) = o` is a guard even where the facts in scope say that `o` is a `some`. A `=` binds only after `let`: a guard's term that one follows, `| x, n = m =>`, is refused at the `=`, a comparison being written `==`. A guard takes no [alternatives](#alternatives); the value they would test is written as the head. A guard's term is an operand, so a lambda or a function type stands in one in parentheses, and a `let` chain in none: what it would name is bound in the arm's body. A guard holds no `!`: it decides which arm is taken, so an action it would test is bound inside an arm, `| p => let held = action!; match | held => … | _ => … end`, and one written in a guard is refused as `action in a guard`.

`| a && b =>` and `| a, b =>` take their arm at the same values, and each reads `b` only where `a` holds. The first is one condition, so where it fails the arms after it know that it did, as they do of any lone condition; the second is two guards, and either may be a `let`. Why: [An arm is taken by its patterns, then its guards](design/surface/an-arm-is-taken-by-its-patterns-then-its-guards.md).

### The arm that cannot fail

A final arm whose pattern takes nothing apart that could fail — most often a bare `_` — takes every value the arms before it leave.

```crs
use /std/{Nat, Option}

pub def or_zero(option: Option(Nat)) -> Nat =>
    match option | some(value) => value | _ => 0 end;
```

After arms that each take the scrutinee itself apart — constructors, `true` and `false`, `Nat` shapes, runs under `[` and `0x[` — a final arm may bind a name, which names the value those arms leave: under a head that is an expression, `match n + 1 | 0 => … | m => … end`, it is that value's one name. A name that is a constructor of the family the arms take apart is refused there, since it binds every value they leave where the case was likely meant: `| none =>` after `| some(x) =>` is written `| none() =>`. A literal's dispatch names no constructor, so over one any name binds. Under a head that is itself a name, the final arm's name only renames it, which `renaming-binder` reports ([`curios check`](usage.md#check)). A match whose only arm is a name or `_` is accepted, and is a `let`.

### A match with no head

A `match` that writes no scrutinee is guards alone: each arm is a list of guards, the arms are tried from the top, and the final arm is `| _ =>`, which is required.

```crs
use /std/{Bool, Map, Nat, Str}

pub def found(condition: Bool, map: Map(Str, Nat), key: Str) -> Nat =>
    match
    | condition => 0
    | let some(value) = Map/try_get(map, key) => value
    | _ => 1
    end;
```

## Declarations and modules

A program is top-level items followed by one final term, the description it performs, which may sequence with `!` directly, as a function's body does. A module is top-level items alone.

The final term is performed through `/std/Program`, the concept whose `execute` says what a value of a type does as a whole program, so its type is any with a witness there:

- an `Io({})` is the program itself; no other result has a witness, so a final term that computes a value discards it explicitly;
- an `Io/Try(E, {})` whose `E` has a `Show` witness is run, and a failure is written to standard error as it shows and ends the program with status `1`;
- a `()` is an empty program.

A `/std/Test({})` closes no program: a test is [declared](#test-declarations) and run by `curios test`, which presents what it found.

Each tail of the final term closes the program: a tail is reached through a `let`, and through a `match` to each of its arms, so two arms may close one program at two types. A written goal is asked at `Io({})`. A program's function keeps its own result type and is called as the final term, which `/std/Program` performs with no `Program/execute` written:

```crs
use /std/{Io, File, Path, print}
use /std/ops/{Monad}

def main() -> Io/Try(Io/Error, {}) =>
    let text = File/read_all_text(Path/of_str("notes.txt"))!;
    Monad/lift(print(text));

main()
```

### Top-level definitions

A value or a function is declared by `def`, which states its type, by an annotation or as a function's parameters and result type. A value follows `=`, and a function's body `=>`, as a lambda's and an arm's do; a test's body and a method's follow `=>` too, and a witness's premises are its signature's, `satisfy (@A: Type, use Show(A)) -> Show(Bag(A)) { … }`.

A `let` declares nothing. Outside a declaration, the first one opens a program's final term, whether or not it states its type, and a module, which has no such term, refuses it. Why: [A declaration is written `def`, and a `let` only binds](design/surface/a-declaration-is-written-def-and-a-let-only-binds.md). A top-level definition's value is checked at the type its annotation states, and holds no `!`: a definition that sequences is a function, of no parameters where it takes none.

A top-level value is computed the first time the program reads it, once, and not at all where nothing reads it, as a recursive value is: a program that never reads a value whose computation does not end runs to its end, and one that reads it stops where it reads it. Why: [A top-level value is computed where its unit is compiled](design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md).

```crs
use /std/{Nat, Option}

pub def zero: Nat =
    0;

pub def map(@A: Type, @B: Type, value: Option(A), f: (A) -> B) -> Option(B) =>
    match value
    | some(x) => Option/some(f(x))
    | none() => Option/none()
    end;
```

A top-level definition is in scope of its own body and of every other's, and definitions that need one another are one recursion ([Recursion](#recursion)).

### Test declarations

A `test` declaration names a check: a description of type `/std/Test({})`, built with that module's combinators. `curios test` runs a unit's tests, module by module in the order they are declared, and is the only build that compiles them ([`curios test`](usage.md#test)).

```crs
use /std/{Nat, Eq, Test}

test the_answer_holds =>
    Test/assert("twenty-one doubled is forty-two", 21 * 2 == 42);

def _right_identity(n: Nat) -> Eq()(n + 0, n) =>
    Eq/refl();
```

A test takes no parameters. A claim about every instance is a proposition, not a description: it is a `def` whose type states the claim and whose body proves it, checked on every build, as the second declaration above is, its `_` marking a declaration that exists for its type. Why: [A test is a declared description, and a proof is a `def`](design/tooling/a-test-is-a-declared-description-and-a-proof-is-a-def.md).

A claim checked at chosen instances is a definition answering `Test({})`, run over a table: `test table => Test/all(List/map(cases, ((a, b)) => claim(a, b)));` is one test over the author's cases, reporting each case that fails by its position: the cases are independent, so each runs whatever the others found. `Test/step(label, test)` names a part of a test the same way, its label leading the path of each failure the part reports.

A test's path is its report line and what [`curios test --filter`](usage.md#test) selects by prefix, and nothing else names it: its name binds nothing, and is unique among its module's declarations. A test is never `pub`, and no documentation comment precedes one.

`Test(A)` is a monad: a test's body sequences assertions, `Io` actions and fallible actions with `!`, at its fixed type `Test({})` and through the declared embeddings, and ends in a `Test({})`. A failed assertion or a lifted error stops that test, past what `Test/all` gathers of its independent cases.

### Modules

A module declared by its name alone loads its file, `Name.crs`. An inline module holds its items in braces.

```text
pub mod Nat

pub mod Internal {
    pub def value: Nat = 1;
}
```

A unit's root — the file handed to `curios run`, a package's `lib.crs` or `exe.crs`, a file checked as a module of its own — loads its modules from the directory it sits in, and every module below it from its stem's directory: `mod Nat` in `main.crs` loads `Nat.crs` beside it, and `Nat`'s own modules load from `Nat/`. Below its unit's root a module's path and its file's path are one string, so `Nat/Lt` is `Nat/Lt.crs`. A root's stem is in no name, so no path names `exe`, `lib` or `main`: `util` below `main.crs` is `/util`. Roots in one directory share it, and a file two units both declare is refused ([What a package is made of](usage.md#what-a-package-is-made-of)). Two modules of one unit never keep theirs in one directory, as two would whose directories are links to one.

### Imports and re-exports

`use` imports a group: a braced list, `path/{…}`, or a glob, `path/*`. There is no `use path;`: a single import is `use /std/{Nat}`. A group with no path, `use /{Name}`, imports from the compilation root, which is how a nested module of a program or of a loose module reaches a root declaration; a library's reaches its own through its mount, `use /<package>/{Name}`. `pub use` re-exports what it imports, and its path starts at the root, `pub use /std/{Nat}`, or at what the module declares or exports, never at what a plain `use` brings in.

```text
use /std/{Nat, Bool}
pub use Option/*
use /std/Nat/{Lt}
use /{Owner}
```

A `use` takes effect where it is written: the items after it see what it imports, and the items before it do not. A module's own declarations have no such order and are in scope throughout it.

In a group, a bare name imports both a module and a value of that name, where both exist. `mod Name` imports only the module, and `def Name` only the value.

```text
pub use List/{def List}
use Package/{mod Syntax, def parse}
```

### Visibility

One rule governs every declaration, in both namespaces:

> A declaration written **without** `pub` in module `M` is visible exactly within `M`'s subtree — `M` itself and its descendants at any depth. A declaration written **with** `pub` is visible wherever `M` itself is visible, too.

A path is reachable where the rule holds at each of its hops, and the root's subtree is the whole program. So a module may name its ancestors' private declarations, and its ancestors and siblings may not name its own: `Owner/Worker` reaches a private binding of `Owner`, written absolute or imported since a relative path never climbs, while neither `Owner` nor `Owner/Other` reaches a private binding of `Owner/Worker`. Privacy points down the tree.

`pub` in a private module means wherever that module is visible, not the whole program: a public module re-exports chosen names out of a private child.

`struct`, `induct` and `concept` take a second `pub`, before their sort, which exposes their representation under the same rule. A private representation is open throughout its module's subtree, so an abstraction may be built across several files without exporting how.

A glob, `use M/*` or `pub use M/*`, imports what `M` exports and never a private declaration of its subtree, which is reached only by naming it. `use /*` imports what a program declares at the root, and none of the units mounted there.

A public interface mentions only what its consumers reach, and neither reads a field, builds a value nor matches one of a representation that is private to them. A public type writes no private one, in an arm of a `match` as elsewhere; `pub def Alias: Type = Hidden;` is a second name for it, and stands. Why: [Privacy is scoped to a subtree](design/surface/privacy-is-scoped-to-a-subtree.md).

## Recursion

A declaration is in scope of its own body and of every other's, wherever each is written, so it may call itself with nothing said, and declarations that need one another, through the names they write or the witnesses they resolve to, are one recursion, which the compiler finds. Only a declaration recurses: a `let` names nothing but what stands before it. Why: [Only a declaration recurses](design/surface/only-a-declaration-recurses.md).

```crs
use /std/{Bool, Nat}

pub def even(n: Nat) -> Bool =>
    match n | 0 => true | p + 1 => odd(p) end;

pub def odd(n: Nat) -> Bool =>
    match n | 0 => false | p + 1 => even(p) end;
```

Definitions and witnesses recurse together, and so do families, structures or concepts among themselves; a type and a definition that need each other are refused, naming both, and so are types of two kinds. Members need one another in their bodies: two whose signatures need each other are refused, as is a signature that needs a witness that needs its declaration. Why: [A declaration is a function of what it reads](design/compilation/a-declaration-is-a-function-of-what-it-reads.md).

A function that loops over what a block holds is a declaration beside the one the block stands in, and takes what it reads of the block as parameters. A fact is one of them: `count_from` below is handed the bound it reads `values` under.

```crs
use /std/{Bool, List, Nat}
use /std/Bool/{Holds}

pub def count(values: List(Nat), wanted: (Nat) -> Bool) -> Nat =>
    count_from(values, wanted, List/length(values));

--- How many of the first `left` of `values` are wanted.
def count_from(
    values: List(Nat),
    wanted: (Nat) -> Bool,
    left: Nat,
    @h: Holds(left <= List/length(values)),
) -> Nat =>
    match left
    | 0 => 0
    | rest + 1 =>
        let before = count_from(values, wanted, rest);
        match wanted(List/get(values, rest))
        | true => before + 1
        | false => before
        end
    end;
```

A value names itself only under a lambda, where it is a recursive value computed the first time it is read. A lambda the value's own initializer calls, itself or through a function it hands the lambda to, runs before the value exists. The compiler refuses the program where it can follow that call, as in `def n: Nat = apply(() => n);` where `apply` calls its argument. Where it cannot, as through a function a call answers, the program stops as it reads the value, and says which.

The types of a recursion hold one another in their cases and fields, never in what they are indexed by: a family's parameters and indices, and a structure's or a concept's parameters, name nothing of their recursion. So `induct S: (W) -> Prop | mk(v: W): (v) end` is refused beside `induct W: Type | base() | wrap(x: W, s: S(x)) end`.

A recursion need not end: a program that runs may loop. A type or a proof computes only through a recursion shown to end: along every way round it that could go on for ever, some argument keeps coming back smaller. Which argument may differ from one way to another, as where a merge goes on from either of its two lists. Smaller than an argument are a part a `match` takes out of it, a field of it or of that part, an element `List/get` reads from it or that `List/map` and `List/fold` hand on from it, what a function in it answers or a part of that, however deep the function stands, and, where it is a `Nat` a guard shows is not zero, that number less a literal of one or more, or divided by a literal of two or more. What is left of a smaller `Nat` once any other is taken off it is smaller too. A recursion that goes down by what only a proof shows, `n - size` where a hypothesis says that `size` is not zero, is written with `Nat/descend`, which takes the number it goes down by and, at each call, a proof that it went down. No `Int` counts as smaller than another, so a recursion over one counts by a `Nat`. A part of a proof is smaller only where its constructor writes its type as a declared proposition, or as a function that answers one, and the round hands it, or what it answers, to a parameter written at that proposition, and only where the proof it is taken out of was itself such a part, or a parameter written at a declared proposition: a proof held in a tuple, in a list or in a datum is not, so a premise is a payload of its own. What another function answers is known to be a part only where working it out comes to one: a recursion that goes on from what `List/find` answers is not shown to end, and one that searches the list by its own `match` is. A recursion not shown to end is accepted where one of its branches answers a value that needs neither the branch's guard nor the recursion itself, `Prime { n = 2 }` for a loop that answers a `Prime`, or where the compiler can make a value from the type it answers or from its parameters. It is refused otherwise, `def spin(n: Nat) -> False => spin(n)` among them. A type or a proof may name one, and there it stands as it is written: what is proved of its answer holds of every value of the type it answers. A refusal that waits on one names it, with the calls that keep it from being shown to end where it is of the same package. Why: [A recursion not shown to end answers a type that has a value](design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md).

`pages` below goes down by a `size` that only a proof shows is not zero, and `pages(7, 3)` is `3` by `Eq/refl()`. Written as a call of itself, `pages(n - size, size)`, it runs as well, and nothing computes it in a proof.

```crs
use /std/{Nat, prove}
use /std/Bool/{Holds}

--- How many pages of `size` hold `n` lines.
pub def pages(n: Nat, size: Nat, @h: Holds(size != 0)) -> Nat =>
    Nat/descend(
        (left: Nat) => left,
        (_) => Nat,
        (left, rest) =>
            match left | 0 => 0 | _ => rest(left - size, prove()) + 1 end,
        n);
```

## Inductive declarations

An inductive declaration introduces a family and its constructors.

```crs
pub induct Option(A: Type): pub Type
| some(A)
| none()
end
```

Parameters follow the name, each named, `_` holding the place of a name nothing reads, and a list holds at least one: a family with none has no list, `induct Empty: Type`. A parameter marked `@` is implicit at the type, and every plain or `@` parameter is implicit at the constructors. A parameter `use Concept(args)` is a premise the family is declared under, a witness slot of the type and of every constructor ([A type declared under a premise](#a-type-declared-under-a-premise)).

The result is a sort, or an index telescope and a sort:

```crs
use /std/{Nat}

pub induct Stack(T: Type): (length: Nat) -> pub Type
| empty(): (0)
| push(@n: Nat, head: T, tail: Stack(T)(n)): (n + 1)
end
```

A family with both is a function of its parameters answering a function of its indices, and is applied as it is declared: `Stack` has type `(T: Type) -> (length: Nat) -> Type` and is written `Stack(T)(n)`, so `Stack(T)` is itself the family `(length: Nat) -> Type` a match over it takes apart. A family with only parameters, or only indices, takes them in one call: `Option(A)`, `Tagged(3, s)` below. Why: [A call fills one parameter group](design/theory/a-call-fills-one-parameter-group.md).

An index may be named or bare — `(length: Nat)` and `(Nat)` are both well-formed — and never takes `@`. An index's name is not in scope in the constructors: it shows in the family's printed signature, and a later index may depend on it, which is what makes the result a telescope rather than a list of types.

```crs
use /std/{Nat, List}

pub induct Tagged: (size: Nat, contents: List/Sized(Nat, size)) -> pub Type
| tag(@size: Nat, @contents: List/Sized(Nat, size)): (size, contents)
end
```

Each constructor of an indexed family states the indices it produces after `:`, and a constructor of a family with no indices states none.

A constructor's payload is a signature: each member is plain, `name: type` or its type alone, or `@`, written with its name, so `at(n: Nat, @_: Holds(0 < n))` takes its bound as an implicit argument. A payload takes no `use` member, and an index takes no mark.

An inductive proposition is declared at `Prop`:

```crs
pub induct Eq(@A: Type): (left: A, right: A) -> pub Prop
| refl(@value: A): (value, value)
end
```

The outer `pub` exports the family's name. The inner one exports its constructors and every way of taking it apart; without it, building and matching it are kept to the declaring module's subtree.

A match on a proposition answers a proposition. It answers data only where no constructor applies, or where the proposition declares one whose every payload its indices determine, as `Eq` does: which proof was given is not there when the program runs. An arm `_` alone looks at none, so `match h | _ => 0 end` is always allowed. A proof such a proposition holds is taken out by a match that answers it, and used from there: `let inside: Holds(i < n) = match h | both(inside, _) => inside end;`.

Inductives may name one another ([Recursion](#recursion)). A payload may be of the family being declared, or a function that answers it, and never a function that takes it: `mk(f: (Bad) -> Nat)` is refused in `Bad`. Why: [Strict positivity modulo polarity](design/theory/strict-positivity-modulo-polarity.md).

## Structure declarations

A structure is a nominal record whose fields may depend on one another.

```crs
pub struct Pair(A: Type, B: Type): pub Type {
    fst: A,
    snd: B,
}
```

A structure whose one plain field has no label wraps it: `Meters { 3 }` builds it, and `.0` projects it. Beside another plain field, a plain field has a label.

```crs
use /std/{Nat}

pub struct Meters: pub Type {
    Nat,
}
```

The outer `pub` exports the type's name. The inner one exports building it and projecting it; without it, both are kept to the declaring module's subtree. A structure at `Prop` holds only propositions.

Parameters are written as an inductive's are: plain, `@`, or a premise `use Concept(args)` ([A type declared under a premise](#a-type-declared-under-a-premise)).

A field is plain or hidden, and a label is a name of its own: `_` labels no field, in a structure or a tuple type. A hidden field is written under `@` with its label, `@label: type`, and takes no position among the plain fields: a literal and a pattern leave it out or write it under its mark, `@label = …` or `@label` alone, a projection `.N` counts only the plain ones, and a projection reads it by its label. Why: [A hidden member takes no position](design/theory/a-hidden-member-takes-no-position.md).

```crs
use /std/{Nat, List}
use /std/Bool/{Holds}

pub struct Positive: pub Type {
    n: Nat,
    @positive: Holds(0 < n),
}

pub struct Batch: pub Type {
    @len: Nat,
    items: List/Sized(Nat, len),
}
```

A field takes no `use` member, since a structure's premise is a `use` parameter, and a tuple type's field takes no mark.

Structures may name one another in their fields, and a structure itself ([Recursion](#recursion)), each holding itself through a family, as `Node` below holds `Edge` through an `Option`: a structure that reaches itself through its fields, its tuples' components and, declared at `Type`, its functions' results alone is refused, and is declared as an `induct` ([Strict positivity modulo polarity](design/theory/strict-positivity-modulo-polarity.md)).

```crs
use /std/{Nat, Option}

pub struct Node: pub Type {
    value: Nat,
    next: Option(Edge),
}

pub struct Edge: pub Type {
    weight: Nat,
    to: Node,
}
```

### Structure literals

A structure value names its type and gives its fields. Its head may be applied, and an applied head is the type written as anywhere else: a call of the type, taking the marks, the `?` holes and the omitted hidden arguments a call takes. An empty argument list is a call too, never the bare head: `Box() { … }` leaves `@A` to inference as `Box()` does in a signature, and `Pair() { … }` is refused as `Pair()` is.

```text
Pair { fst = 1, snd = true }
Pair(Nat, Bool) { fst = 1, snd = true }
Box(@Nat) { value = 1 }
Api { base = 3, bump(x) => x + 1 }
```

A field is written `label = value`, and `label` alone is `label = label`: `Pair { fst, snd }` takes both values from the names in scope. A value with no label is refused, save in a structure whose one plain field has none, `Meters { 3 }`. The fields are written in their declared order, each once, and checked in it. A field written as a function definition is a lambda assigned to it. Why: [A structure is written by its field names](design/surface/a-structure-is-written-by-its-field-names.md).

A hidden field is left out, filled as a call's omitted `@` argument is, or written under its mark, at its place in the declared order: `@label = value`, or `@label` alone for `@label = label`.

```text
Positive { n = 4 }
Batch { @len = 2, items = two }
Batch { @len, items }
```

### Structure update

A leading `..base` copies a value of the same structure, and the entries after it replace fields.

```text
Pair { ..pair, snd = false }
Pair(Str, Nat) { ..pair, fst = "new" }
```

A spread copies the plain fields, and a hidden field is filled anew, as in any literal: the base's own is written where it is meant, `Batch { ..s, @len = s.len }`.

The spread stands first and once. An override is written as a literal's entry is, `snd = false` or `snd` alone, and the overrides follow the declared order. The head may choose other parameters, and every copied and replaced field is checked at them, so dependent fields stay consistent.

Tuple and string literals have no update form. A spread in a list or a packed literal concatenates ([List literals](#list-literals)).

## Concepts and witnesses

A concept is an interface shaped as a record, a witness is a registered value of a concept at some types, and a `use` parameter asks the compiler to go and find one. Together they give ad-hoc polymorphism, which is how `+` knows what adding means at a type of yours.

### Concept declarations

A concept has parameters, possibly none, a representation sort, and a list of fields. The sort follows a structure's rule: `: pub Type` declares an *unsealed* concept, and `: Type` a *sealed* one, whose representation is private to its module's subtree, so only there may a witness be declared, a concept value be written, updated or taken apart. Resolution, `use` parameters and a method called by its path work alike for both, and the concept's name has its own visibility.

```crs
use /std/{Str}

pub concept Show(A: Type): pub Type {
    show(A) -> Str,
}

pub concept Monad(M: (Type) -> Type): pub Type {
    pure(@A: Type, A) -> M(A),
    bind(@A: Type, @B: Type, M(A), (A) -> M(B)) -> M(B),
}
```

Every field is a method, named by its path in the concept's namespace: `Show/show(value)` asks for a witness of `Show(A)` and projects its `show`, as an operator does.

A method's call takes the concept's parameters and the witness in one parameter list with the method's own, so a method is called once, as it is declared: `Show/show(value)`, `Fun/name(@Pair)` for a `name() -> Str` at `Pair`, and `Show/show(@Nat, use loud, n)` with its witness written.

A field that is no function is reached by the call that gives the witness, `Held/Carrier(@Nat)`, and a method named where a function is expected is its field of the witness its type resolves: `List/map(xs, Show/show)`. A method is a field of its concept, and no definition of its own.

Concepts may name one another's dictionaries in their methods' types ([Recursion](#recursion)), and hold one another through a family, as structures do ([Structure declarations](#structure-declarations)). A superclass cycle — `use B(A)` in `A` and `use A(B)` in `B` — is refused.

The fields are a telescope: a field's type may name the fields before it. In a method's call such a name is the matching field of the resolved witness, so the call's type constrains that witness's own implementations.

```crs
use /std/{Eq}

pub concept Idem(A: Type): pub Type {
    op(A) -> A,
    law(x: A) -> Eq()(op(op(x)), op(x)),
}
```

A field whose type is a proposition about the fields before it is a law. A witness of such a concept supplies the proof of the law at its own implementations, so a witness that breaks it is refused where it is declared.

A field whose result is a sort is a type each witness chooses. `Div`'s `Ok(A) -> Prop` is how each carrier states its own division precondition, and a witness supplies it as any other field:

```crs
use /std/{Nat}
use /std/ops/{Rem}

pub struct Hours: pub Type {
    Nat,
}

satisfy Rem(Hours) {
    Ok(b) => Nat/NonZero(b.0),
    rem(a, b) => Hours { a.0 % b.0 },
}
```

A field written `use` is a superclass, unnamed. Its type reduces to a concept application, as a `use` parameter's does, so an alias of one is a superclass too. A field takes no `@`: a concept's hidden members are its superclasses. A superclass that a `use` parameter of the concept answers, itself or through a superclass of its own, is refused: the concept is about the dictionary it takes, and that superclass would be a second copy of it.

```crs
use /std/{Ordering}
use /std/ops/{Cmp, Eql}

pub concept Ord(A: Type): pub Type {
    use Eql(A),
    use Cmp(A),
    ord(A, A) -> Ordering,
}
```

So a local `Ord(A)` witness answers an `Eql(A)` goal through its superclass.

A concept at `Prop` has proof-irrelevant witnesses, which leave nothing at run time.

### Witness declarations

`satisfy` registers a witness, which has no name. Its type is a concept application, written as any call is — `satisfy Named(@Nat) { … }` over `concept Named(@A: Type)` — and its body supplies the concept's fields, or holds `..` alone, for the compiler to write them ([Derived witnesses](#derived-witnesses)).

```crs
use /std/{Nat, Show}

pub struct Meters: pub Type {
    Nat,
}

satisfy Show(Meters) {
    show(m) => Nat/to_str(m.0),
}
```

A witness may take implicit parameters and require other witnesses, in a telescope separated from the concept application by `->`. It takes no explicit parameter, and each implicit one is to be read off the application: `satisfy (@a: Nat, @b: Nat) -> Tagged(Gap(a + b))` is refused, since a sum does not say which two numbers it is of.

```crs
use /std/{List, Show, Str}

pub struct Bag(A: Type): pub Type {
    List(A),
}

satisfy (@A: Type, use Show(A)) -> Show(Bag(A)) {
    show(bag) => List/fold(bag.0, "", (value, result) => Str/concat(result, Show/show(value))),
}
```

A witness is keyed by its concept and by the head of each of the concept's arguments, which its signature spells: an inductive, a structure, an intrinsic type or a tuple type's shape, applied or not, or a family applied in part, written as a lambda, `(A: Type) => State(S, A)`. Neither a function type nor a parameter by itself has a key, so no witness stands at every type, and a dictionary the concept takes is no part of one ([A type declared under a premise](#a-type-declared-under-a-premise)). One witness at most stands at a key in a whole program, declared where its concept or a head of its key is, and its `use` premises are smaller than its own application, a dictionary weighed in neither. Why: [Concepts resolve with global coherence](design/surface/concepts-resolve-with-global-coherence.md).

A premise in scope answers before the arms of a `match` or the fields of a tuple are read, so a call whose type only they say is given it: under `use Named(List(A))`, `told(match b | true => ns | false => ns end)` is read at `A`, and is written `told(@Nat, …)` where `ns` is a list of numbers.

Witnesses may resolve through one another, and a witness through its own key ([Recursion](#recursion)); the superclasses of each read through its key as the registered witnesses once the recursion is shown to end ([Concepts resolve with global coherence](design/surface/concepts-resolve-with-global-coherence.md)). A method written by another method of its witness — `le(a, b) = Bool/not(b < a)` — reads that method alone, so only a method that reaches itself makes its witness recursive. A witness not shown to end unfolds nowhere, and the types among its fields with it: where the `div` of a `Div(Money)` divides again by `/`, `Div/Ok` is read at no `Money`, and no bound of that `/` is proved. A function that loops by its own name, which `div` calls, leaves the witness to unfold.

```crs
use /std/{Nat, Show, Str}

pub induct Tree: pub Type
| leaf(Nat)
| node(Forest)
end

pub induct Forest: pub Type
| nil()
| cons(Tree, Forest)
end

satisfy Show(Tree) {
    show(t) =>
        match t | leaf(n) => Show/show(n) | node(f) => Show/show(f) end,
}

satisfy Show(Forest) {
    show(f) =>
        match f
        | nil() => ""
        | cons(t, rest) => Str/concat(Show/show(t), Show/show(rest))
        end,
}
```

A concept with no parameter, or with none but dictionaries, has no registered witness: a value of it is supplied to a `use` parameter.

A second dictionary for an unsealed concept at the same key is an ordinary concept value, supplied explicitly; a sealed concept refuses the literal outside its module. Laws held by a concept of their own are a value of it in the same way, over the dictionary they are of: the reversed order below takes its comparisons, its order and each of its laws from `Nat`'s, with the operands swapped, and `List/sort` takes the laws beside it.

```crs
use /std/{Eq, List, Nat}
use /std/ops/{Cmp, Ord}

pub def descending(values: List(Nat)) -> List(Nat) =>
    let compared: Cmp(Nat) = Cmp { lt(a, b) => b < a, le(a, b) => b <= a };
    let reverse: Ord(Nat) = Ord { use _, use compared, ord(a, b) => Ord/ord(b, a) };
    let laws: Ord/Lawful(Nat, use reverse) =
        Ord/Lawful {
            flips(a, b) => Ord/Lawful/flips(b, a),
            trans(a, b, c, p, q) => Ord/Lawful/trans(c, b, a, q, p),
            eq(a, b, h) => Eq/sym(Ord/Lawful/eq(b, a, h)),
            is_lt(a, b) => Ord/Lawful/is_lt(b, a),
            is_le(a, b) => Ord/Lawful/is_le(b, a) };
    List/sort(@_, use reverse, use laws, values);
```

### Derived witnesses

A witness whose body is `..` alone is derived: the compiler writes its body from the declaration of the type in its key. `satisfy Spell(Point) { .. }` derives one, and so does `satisfy (@A: Type, use Spell(A)) -> Spell(Tree(A)) { .. }` under a telescope; either may recurse with written witnesses. The dots are no entry — nothing stands beside them and they take no comma — so a body is written whole or derived whole. The signature is the author's, and registers, keys and meets the orphan and sealing rules as a written witness does. Why: [A witness body may be written by the compiler](design/surface/a-witness-body-may-be-written-by-the-compiler.md).

`Spell`, `Eql`, `Eql/Lawful`, `Cmp`, `Ord`, `Ord/Lawful`, `Hash` and `Hash/Key` derive; every other concept refuses the form by name, and a written witness stays the norm. A derived `Eql/Lawful` proves the laws of the `Eql` its key resolves, derived or written, where what proves an omitted bound proves that it holds equal the values that are one and no others. A derived `Cmp` reads the `Ord` of its own key, which holds it, so the two are one recursion, and a derived `Ord/Lawful` proves its laws of the order a derivation writes, beside an `Ord` that computes it. A derived `Hash/Key` proves its law of the order and the encoding a derivation writes, so it is derived beside a derived `Ord` and `Hash`, and its type keys a `Map` and fills a `Set`. `Eql`, `Eql/Lawful`, `Ord`, `Ord/Lawful` and `Hash/Key` compare two values, so each refuses a payload whose type reads an earlier one that the two need not share. They share one that an index of their type fixes.

```crs
use /std/{Nat, Spell}
use /std/ops/{Cmp, Eql, Ord}

pub struct Point: pub Type {
    x: Nat,
    y: Nat,
}

pub induct Tree(A: Type): pub Type
| leaf(A)
| node(Tree(A), Tree(A))
end

satisfy Spell(Point) {
    ..
}

satisfy (@A: Type, use Spell(A)) -> Spell(Tree(A)) {
    ..
}

satisfy (@A: Type, use Eql(A)) -> Eql(Tree(A)) {
    ..
}

satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Tree(A)) {
    ..
}

satisfy (@A: Type, use Ord(A)) -> Cmp(Tree(A)) {
    ..
}

satisfy (@A: Type, use Ord(A)) -> Ord(Tree(A)) {
    ..
}

satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(Tree(A)) {
    ..
}
```

The key is a declared `induct` or `struct` whose representation is open where the witness is declared, and every payload that is a value goes through its own witness, resolved in the witness's scope. A proof takes no part: two values that differ in one alone compare equal, and `Spell` writes it `?`. `Spell` refuses a payload that is a type, which no value spells. What each concept's body is, is [A witness body may be written by the compiler](design/surface/a-witness-body-may-be-written-by-the-compiler.md)'s.

### Superclass fields in literals

A concept's superclasses are hidden members of a concept value. They take no position when it is read: a projection `.N` counts the methods alone, and a pattern writes no superclass. A literal writes the methods by label, in their declared order. A superclass has no label and is written by its place: before each method, `use value` entries fill the superclass slots before it, from the first. A slot left out is resolved, and `use _` holds a slot's place to the same effect, so `Both { use _, use second, both = … }` supplies the second of two superclasses alone.

```text
Ord { use custom_eql, use custom_cmp, ord = reversed }
```

A witness's body writes none: a `use` entry in a `satisfy` is refused by name, and resolution fills every superclass of a registered witness.

In an update, a spread copies the superclasses from the base. A `use value` after the spread replaces the next superclass slot after the entries before it, and `use _` leaves one as the spread copied it.

### Witness parameters and arguments

A witness parameter is written `use Concept(args)` in a function type or a definition's parameters. It has no name, and the body resolves from it ahead of the registered witnesses. A slot left out takes the nearest `use` member in scope that answers it, the last written first, one that would give a number, a character or a tuple written in the call a type it cannot have passed over; then a superclass of one, the fewest steps away, two at one distance being refused as ambiguous; then the registered witness. Its type reduces to a concept application; any other type is refused where the parameter is declared, and a proof to be discharged is an `@` parameter instead. A dictionary a program names is an ordinary value — a `def` or a `let` of the concept's type, a plain parameter, or an `@` one that a later type names — and fills a witness slot through `use value`. An `@` one that no later type names is refused, since no call could fill it.

```crs
use /std/{List, Show, Str}

pub def join(@A: Type, use Show(A), values: List(A)) -> Str =>
    List/fold(values, "", (value, result) => Str/concat(result, Show/show(value)));
```

At a call, `use value` supplies a witness explicitly, and resolution does not run for that slot.

```text
join([1, 2, 3])
join(@_, use custom_show, [1, 2, 3])
```

### A type declared under a premise

A `struct`, an `induct` or a concept may take `use Concept(args)` among its parameters, and the dictionary it is applied at is then an argument of the type.

```crs
use /std/{Bool}

pub concept Key(K: Type): pub Type {
    same(K, K) -> Bool,
}

pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
    key: K,
    value: V,
}

pub def holds(@K: Type, use Key(K), @V: Type, slot: Slot(K, V), key: K) -> Bool =>
    Key/same(slot.key, key);
```

The parameter has no name. Where the type is written, the slot is a call's: `Slot(Nat, Str)` leaves it to resolution, and `Slot(Nat, use reversed, Str)` fills it. A structure literal with a bare head takes the dictionary from its expected type, and an inductive's constructors take the parameter as a witness slot.

A concept over a dictionary states what holds of it, apart from the operations it is about: its fields read the dictionary's methods, and it holds no copy of them. Laws are declared at `Prop`, where every field is a proposition, so an operation among them is refused. Its witness at a type is declared at the dictionary resolution finds there and writes none, the dictionary being no part of its key, so one stands at each type. A method of it is called with the dictionary found first and the witness after, and a signature that reads it names the dictionary's concept beside it, since the concept alone names no dictionary.

```crs
use /std/{Bool, Eq, Nat}
use /std/Bool/{Holds}
use /std/ops/{Eql}

pub concept Same(A: Type): pub Type {
    same(A, A) -> Bool,
}

pub concept Lawful(A: Type, use Same(A)): pub Prop {
    eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b),
}

satisfy Same(Nat) {
    same(a, b) => a == b,
}

satisfy Lawful(Nat) {
    eq(a, b, h) => Eql/Lawful/eq(a, b, h),
}

pub def one(
    @A: Type,
    use Same(A),
    use Lawful(A),
    a: A,
    b: A,
    h: Holds(Same/same(a, b)),
) -> Eq()(a, b) =>
    Lawful/eq(a, b, h);
```

What holds of a dictionary written by hand is a value of the concept at it, `Lawful(Nat, use reversed)`, supplied with `use` as any dictionary is: a registered witness answers at the registered dictionary alone. Why: [Concepts resolve with global coherence](design/surface/concepts-resolve-with-global-coherence.md).

## Foreign declarations

A `foreign` declaration introduces a function implemented outside the program: by a WebAssembly module or a JavaScript gateway its package names, by the embedder, or by the host. It is written as a function with no body, its operands and its result in the wire grammar rather than as arbitrary Curios types.

```crs
pub foreign random() -> Nat;

pub foreign frobnicate(Nat, Bytes) -> Nat;

pub foreign log(Bytes) -> Nat;

pub foreign close(Handle) -> {};

pub foreign flip(Byte) -> Byte;

pub foreign read(Handle, Nat) -> {status: Nat, bytes: Bytes};

pub foreign abort(Byte) -> Never;
```

The wire types are `Nat`, `Int`, `Bool`, `Byte`, `Flt`, `Bytes`, `Handle`, `List(T)` and `Option(T)`, written bare: the wire grammar is a closed vocabulary that resolves no names, so `/std/Nat` is refused where `Nat` is meant.

How each wire type crosses is [`curios-abi`](../curios-abi/README.md)'s.

The operands follow the name, as a function's parameters do, each its wire type alone, with no name. No colon stands between the name and the operands, since a declaration's signature is not its type: a call yields an `Io` of the result, so `frobnicate` above is a `(Nat, Bytes) -> Io(Nat)`. Every `foreign` is a function, of no operand where its list is empty: `random` above is a `() -> Io(Nat)`, called `random()`.

A result is a wire type, or a braced list of labeled wire types, the [tuple type](#tuple-types) the call yields. Every field is labeled, each by a name written once; `_`, which a tuple type reads as no label, is refused. `{}` is no result at all, the unit type; `()` is the unit value and never stands here. Two or more fields are a tuple the program projects by label.

A tuple type's labels are part of it, so nothing is invented, dropped or moved: the fields cross in the order written, and a reference result — `Bytes`, `Handle`, `List(T)` or `Option(T)` — crosses in whatever position it is written, as many as the row has. A single result in braces is refused: it is written bare, not `{value: T}`, since one result crosses as itself, and a brace of one field would name a tuple the row cannot carry.

`Never` in place of a result says the call does not return, which differs from returning nothing. It is no type and stands nowhere else. A declaration that states it takes the type its call yields as an implicit argument before its own, so `abort` above is `(@A: Type, Byte) -> Io(A)`, a description that ends the program and so fits a region of any type. That argument joins the operands, so `foreign gone() -> Never;`, of no operand, is `(@A: Type) -> Io(A)` and is called `gone()`.

`List` and `Option` do not nest, and their elements are `Nat`, `Int`, `Bool`, `Flt`, `Bytes` or `Handle`: `List(List(T))`, `List(Byte)` and an `Option` inside a `List` are refused, and a list of bytes is the `Bytes` a row already spells.

## Equality and proofs

Propositional equality, `Eq`, is an ordinary indexed inductive proposition of `/std/Eq`. Its proofs use the constructors, functions and `match` forms of any inductive; `Eq` has no syntax of its own.

```crs
use /std/{Eq}

pub def sym(@A: Type, @x: A, @y: A, proof: Eq()(x, y)) -> Eq()(y, x) =>
    match proof | refl() => Eq/refl() end;
```

A match on an equation reads its right side as its left. Where a side is a variable the other does not hold, the arm solves it, as `sym` does above. Where the right side is a variable the left holds, `f(n)` equal to `n`, the arm reads `f(n)` as `n` instead. Where neither is, the type expected in the arm, or after a `let refl() = e;`, names the left side wherever it named the right:

```crs
use /std/{Eq, Nat}

pub def doubled(
    f: (Nat) -> Nat,
    g: (Nat) -> Nat,
    n: Nat,
    same: Eq()(f(n), g(n)),
) -> Eq()(f(n) + f(n), g(n) + g(n)) =>
    let refl() = same;
    Eq/refl();
```

The right side may stand in that type only in what a call it writes computes to, one call deep. The arm is then checked at the type as it is written, and where the declaration is refused so, it is checked once more with each such call put for what it computes to. A proof by induction rests on it. Below, `mirror(mirror(node(l, x, r)))` computes to a `node` that holds `mirror(mirror(l))`, which `twice(l)` says is `l`:

```crs
use /std/{Eq}

pub induct Tree(T: Type): pub Type
| leaf()
| node(l: Tree(T), x: T, r: Tree(T))
end

pub def mirror(@T: Type, t: Tree(T)) -> Tree(T) =>
    match t
    | leaf() => Tree/leaf()
    | node(l, x, r) => Tree/node(mirror(r), x, mirror(l))
    end;

pub def twice(@T: Type, t: Tree(T)) -> Eq()(t, mirror(mirror(t))) =>
    match t
    | leaf() => Eq/refl()
    | node(l, _, r) =>
        let refl() = twice(l);
        let refl() = twice(r);
        Eq/refl()
    end;
```

A value, or a side that names no variable, is read as the left only where the type writes it: `Holds(b)` is `Eq()(b, true)`, and an equation whose right side is `true` leaves it as it is. The declaration is checked again whole, so one that needs the type of one match as it is written and that of another as it computes is refused, and is written as two, or with a `let` that states what one of the matches answers.

Only the expected type moves: a hypothesis about `g(n)` is still about `g(n)` in the arm, and `Eq/subst` carries one across. `match Eq/sym(e)` reads the left side as the right. Why: [An arm is checked in a context specialized by index inversion](design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md).

`a == b` and `Eq()(a, b)` look like one thing and are two. `a == b` is a `Bool` the program computes as it runs, so it is written only at a type with an `Eql` witness, which says how two of its values are compared. `Eq()(a, b)` is a proposition the compiler checks and erases before the program runs, so nothing is compared at run time and it is stated at any type, functions and types among them. `twice == ((n: Nat) => n + n)` is refused, for want of an `Eql((n: Nat) -> Nat)` witness, yet `Eq/refl()` proves the same two equal, both reducing to one term, and a function may take an equation between two functions as an argument its caller proves:

```crs
use /std/{Eq, Nat}

pub def twice(n: Nat) -> Nat =>
    n + n;

pub def unfolded: Eq()(twice, (n: Nat) => n + n) =
    Eq/refl();

pub def agree(f: (Nat) -> Nat, g: (Nat) -> Nat, same: Eq()(f, g), n: Nat) -> Eq()(f(n), g(n)) =>
    Eq/cong((h: (Nat) -> Nat) => h(n), same);
```

Against `(n: Nat) => n + 1`, the same `Eq/refl()` is refused, the two reducing to different terms. Where a type has witnesses of `Eql` and of `Eql/Lawful`, its decision proves the equation too ([Bounds from the facts in scope](#bounds-from-the-facts-in-scope)).

Two numbers are one term where they compute to one. At `Nat`, a sum brings a successor out of either operand and a product steps on its first, so `n + 1 + 2`, `n + 3` and `3 + n` are one term and so are `2 * n` and `n + n`. At `Int`, an operation computes where both operands show their form, a literal, `Int/of_nat(n)` or `-1 - Int/of_nat(n)`, so at a variable `i + +1 + +2` and `i + +3` are two. And at either `x + y` and `y + x` are two, equal at every value by a law `Nat/add/comm` states and `prove()` writes. So a value at a type that names one is no value at a type that names the other, and `Eq/subst` takes it across:

```crs
use /std/{Eq, List, Nat, prove}

pub def grouped: (x: Nat, y: Nat, z: Nat) -> Eq()(x * (y + z), z * x + y * x) =
    (x, y, z) => prove();

pub def swapped(x: Nat, y: Nat, v: List/Sized(Nat, x + y)) -> List/Sized(Nat, y + x) =>
    Eq/subst((n: Nat) => List/Sized(Nat, n), Nat/add/comm(x, y), v);
```

Why: [Conversion computes, and the library proves the ring](design/arithmetic/conversion-computes-and-the-library-proves-the-ring.md).

### Bounds from the facts in scope

A bound is stated and proved in `/std/Bool`'s vocabulary, which a program imports by name: `use /std/Bool/{True, False, Holds}`. `Holds(b)` is the proposition that the decision `b` holds, the equation `Eq()(b, true)`: it is `True`, proved by `True/qed()` or by `Eq/refl()`, where `b` is `true`, and `False`, which nothing proves, where it is `false`. Reduction computes a comparison of `Nat` or `Int` from its operands and decides nothing else of it: `Holds(0 <= n)` is `True`, and `Holds(n <= n)` is a bound to prove, by `prove()` below or by a lemma of `/std`.

Where a bound that reduction does not decide follows by linear arithmetic from the facts in scope — the hypotheses, their proof fields and the guards of the arms around it — you write no proof of it: the compiler finds one. A structure whose representation is private states nothing of its fields outside its module's subtree, where you could not read them either. A number keeps its bound under a name: after `let p = s.port.number;`, `p` is known to be below what `s.port` says it is. The facts are read together, a guard at the case that a match on a part of it gives, inside the guard's arm or around it, and through a function that makes the check: with `def few(xs: List(Nat)) -> Bool => List/length(xs) < 10;`, the bound `w <= 8` needs no proof in the `w + 1` arm of `match List/length(xs)` where `few(xs)` holds. Each condition of a check is a fact, one that needs the condition before it as well, and so is what a recursive check asks of the rest of a list: where `[i, ..rest] => i < List/length(xs) && List/get(xs, i) == 0 && marks(rest, xs)` is an arm of `marks`, and `marks([i, ..rest], xs)` holds, neither `List/get(xs, i)` nor a call that asks for `marks(rest, xs)` needs a proof. A check asked for is proved a condition at a time, each where those before it hold: with `def ok(xs: List(Nat), i: Nat) -> Bool => i < List/length(xs) && List/get(xs, i) == 0;`, `Holds(ok(xs, i))` needs no proof where the scope says both. Nor does any bound in an arm that those facts show no value reaches. It finds one too for what holds of whole numbers alone, as `2 * a != 3` does. Two facts are multiplied where the bound names their product: `i * w + j < h * w` follows from `i < h` and `j < w`. Of `n / 2` and `n % 2` it knows that the two make `n` and that the remainder is below the divisor, or below its magnitude for an `Int`; by a divisor that is no literal it knows the second alone. It reads at most eight divisions in a search, those the facts join to the bound first, and where one it left may be why a bound is refused, the report names it and the line that states its facts. Of a shift or a power it knows nothing but what a fact in scope states, so a line that states it stands ahead of the proof, as one does for a quotient by `d`: `let _ = Nat/DivMod/of(n, d);` for `Holds(n / d * d <= n)`. A match that says `&&`, `||` or `Bool/not` of what it matches on is read as that operator. Where `a || b` fails, both do: in the `false` arm of a match on `i < lo || hi <= i`, both `lo <= i` and `i < hi` hold. Where it holds, one of them does, and a bound that follows from each of them follows: in the `true` arm of a match on `b == 9600 || b == 115200`, `0 < b` holds. So too where `a && b` fails. A number that a condition chooses between two is read as either of them, so `List/take(xs, Nat/min(n, List/length(xs)))` needs no proof, and neither does a clamp of your own. Why: [A bound that follows from the facts in scope is proved by the elaborator](design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md).

```crs
use /std/{List, Nat}
use /std/Bool/{Holds}

pub def get(
    xs: List(Nat),
    i: Nat,
    m: Nat,
    p: Holds(i < m),
    q: Holds(m <= List/length(xs)),
) -> Nat =>
    List/get(xs, i);
```

`prove`, imported loose from `/std` as `print` is, reaches the same proof where no bound asks for it. It states a fact a term needs, its proposition written or set by the expected type, and at `False` it is the contradiction a match with no arms takes apart. A case of a match the facts rule out takes no arm at all: the same proof closes it where it stands.

```crs
use /std/{Nat}
use /std/Bool/{Holds}

pub def pick(n: Nat, q: Holds(n < 3)) -> Nat =>
    match n | 0 => 10 | 1 => 11 | 2 => 12 end;
```

An equation at a type whose `==` has laws, one with witnesses of `Eql` and of `Eql/Lawful`, is proved as its decision is: `prove()` at `Eq()(a, b)` asks for `Holds(a == b)` from the facts in scope and crosses the laws to the equation. Where a type has an `Eql` and no laws, as one that compares a single field, what `==` answers proves no equation, and a refusal names the laws that would make it. Two sides that are one, as written or as they reduce, ask for neither: `prove()` is a proof of `Eq()(f, f)` at a function type as at `Nat`. A program writes the equation's proof as `prove()` where the expected type names both sides, and as `prove(@Eq()(a, b))` where nothing does — the equation `Eq/subst` or `Eq/cong` rewrites along, or a `let` with no type. `Eql/Lawful/eq` is written by name only where the decision lies beyond what the facts state, as one of two texts that a field of a field states.

An equation in scope is a fact as well, at any type and whichever way round it is written: what is claimed or known of one side is read of the other. From `e: Eq()(f(x), y)` and a proof of `P(y)`, `prove()` proves `P(f(x))`, and under `e: Eq()(o, Option/some(3))` a `match o` needs no `none()` arm. Such a claim is proved by `prove()`, or by a proof left out; `Eq/refl()` proves two sides that compute to one, and reads no fact. Why: [A bound that follows from the facts in scope is proved by the elaborator](design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md).

```crs
use /std/{Eq, Str, prove}
use /std/Bool/{Holds}

pub def same(a: Str, b: Str, h: Holds(a == b)) -> Eq()(a, b) =>
    prove();

pub def moved(F: (Str) -> Type, a: Str, b: Str, h: Holds(a == b), x: F(a)) -> F(b) =>
    Eq/subst(F, prove(@Eq()(a, b)), x);
```

What a `match` answers is claimed with no match of its own. Where a claim waits on a value, `prove()` writes the match on it and proves the claim in each case, as `match s | dot() => prove() | square(_) => prove() end` would, and so does a bound that is left out. A conjunction is proved one condition at a time. It writes no recursion: a claim that holds of `k + 1` because it holds of `k` is proved by a function that calls itself.

```crs
use /std/{Nat, prove}
use /std/Bool/{Holds}

pub induct Shape: pub Type
| dot()
| square(side: Nat)
end

pub def corners(s: Shape) -> Nat =>
    match s | dot() => 0 | square(_) => 4 end;

pub def few(s: Shape) -> Holds(corners(s) <= 4) =>
    prove();
```

Two values of a structure or of a tuple type are one where their fields are, and two built by one constructor where its payloads are. So `prove()` shows such an equation member by member, asking nothing of a proof among them, and a refusal names the member that is not shown. A member whose type names another is compared only where that other computes to one value in both. Where it does not, the refusal names the two, and the proof is written by hand, as by `Eq/cong`; so it is for a structure whose fields its author keeps private.

```crs
use /std/{Nat, Eq, prove}

pub struct Span: pub Type {
    start: Nat,
    length: Nat,
}

pub def moved_back(
    s: Span,
    k: Nat,
) -> Eq()(Span { start = s.start + k - k, length = s.length }, s) =>
    prove();
```

What one call over another comes to is known where a package says so. Where a bound turns on `List/length([..xs, x])`, the compiler looks for the public law of the two, `List/concat/length`, and what it states is a fact, with no line that names it. A law is an equation of two numbers, stated by `Eq()(a, b)` or `Holds(a == b)`: on its left one call over one other, the two handed the law's parameters, each value once, on its right arithmetic over numbers, those parameters and calls of them. It is looked for in the package that declares the inner function, and in `/std` for an operation of the language, as a spread is.

```crs
use /std/{List, Nat}

pub def pushed_last(xs: List(Nat), x: Nat) -> Nat =>
    List/get([..xs, x], List/length(xs));
```

Not every law is one of these. A law with a premise of its own, an inequality, as a filtered list is no longer than the list it is of, and every law of the package being compiled are facts once a line names them, `let shorter = kept_length(xs);`. So is a law of a call that only a fact names: `h: Holds(List/length([..xs, x]) <= n)` proves `List/length(xs) < n` once `let longer = List/concat/length(xs, [x]);` stands before it. A function of your own that builds a list of a known length may answer a `List/Sized` instead, whose count is a proof field, and so a fact wherever the value is named. A refused bound says which call the search applied no law to by itself.

A bound the facts do not imply is refused, the report naming the facts it read and, where the search finds some, values under which they hold and the bound fails, and so is a case of a match that neither they nor the matched value itself rules out.

## Quick reference

| Form | Meaning |
| --- | --- |
| `-- ` | Line comment |
| `--- ` | Documentation comment, attached to the declaration below it |
| `def x: T = term;` / `def f(x: T) -> R => body;` | Declaration of a value / of a function, its type stated |
| `let pattern = term;` / `let pattern: T = term;` | Binding, for what follows it in a body |
| `induct Name(A: Type): Type \| tag(A) \| … end` | Inductive family — a constructor after each bar, its payload in parentheses, empty where it has none; indices stand ahead of the sort, `: (n: Nat) -> Type` |
| `struct Name(A: Type): Type { label: A, … }` | Structure — a record under a name; one plain field alone may leave its label out |
| `concept Name(A: Type): Type { method(A) -> A, … }` | Concept — an interface, each field a method, and `use C(A)` a superclass |
| `mod Name` / `mod Name { … }` | Module in a file of its own, `Name.crs` / written where it stands |
| `foreign name(Nat) -> Nat;` | Function implemented outside the program, its operands and its result wire types |
| `pub` | Export: ahead of a declaration, its name; ahead of the sort of an `induct`, a `struct` or a `concept`, its representation |
| `{}` / `()` | Unit type / unit value |
| `@A: Type` / `@_: T` / `@value` | Implicit parameter or hidden structure field under its name / implicit parameter nothing reads / implicit argument written explicitly |
| `use C(A)` / `use _` / `use value` | Witness parameter of a signature / its place in a lambda / witness argument written explicitly, or a concept literal's superclass |
| `?` | Goal — reports the scope, the type and the fits, and fails the compilation |
| `term!` | Monadic bind through `Monad`, lifting an action of another monad through `Monad/Lift` |
| `"""` … `"""` | Block string — the lines between the delimiters, their shared indentation removed |
| `0x[...]` | `Bytes` literal — the prefix glued to the bracket |
| `Name { label = value, ... }` | Structure or concept literal; `label` alone is `label = label`, and `@label` writes a hidden field |
| `Name { ..base, ... }` | Structure update |
| `struct Slot(K: Type, use Key(K)): …` | A type declared under a premise — the dictionary is an argument of the type |
| `match term ... end` | Typed elimination or dispatch |
| `[a, b, ..rest]` / `0x[a, ..rest]` | A run — a list or `Bytes` literal written as a pattern, its rest a binder |
| `\| pattern, guard, … =>` | An arm taken where its pattern matches and each guard passes: a `Bool`, or `let pattern = term` |
| `match \| guard, … => … \| _ => … end` | A match with no head: guards alone, closed by a default |
| `test name => body;` | Test — a `/std/Test` description, run by `curios test` |
| `satisfy C(args) { ... }` | Registered witness, which has no name |
| `satisfy C(args) { .. }` | Derived witness — the compiler writes the body |
| `satisfy (@A: Type, use C(A)) -> D(args) { ... }` | Witness under a telescope |
| `use /std/{Nat}` / `use /std/*` / `use /{Name}` | Import a group, what a module exports, or a name of the compilation root |
