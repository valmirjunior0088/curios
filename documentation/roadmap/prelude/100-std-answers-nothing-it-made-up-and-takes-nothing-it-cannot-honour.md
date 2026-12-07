# `/std` answers nothing it made up and takes nothing it cannot honour

**These are bugs, shown below, and one rule behind them.** `/std` takes a value its own writer or its host cannot honour where a type could refuse it, and answers less than it was asked where a bound could state what it needs: an element whose name holds markup is written as that markup, a port of 70000 fails as a name that resolves to nothing, and a parser asked for four bytes of two answers two. [`/std` invents no value where a proof belongs](../../../curios-prelude-build/README.md#std-invents-no-value-where-a-proof-belongs-and-text-is-addressed-by-position) states the rule of an answer, and nothing states it of an argument. It is taken ahead of [A resource and what uses it name their scope](101-a-resource-and-what-uses-it-name-their-scope.md), whose next step is an investigation nothing here waits on (decided by the user on 2026-12-06).

**Its next step is a delivery, stage 5.** The investigation that was stage 1 answered every open point, each under *Settled*.

## What is wrong today

Every probe named below ran on standard input at `a8acc8695`.

### An argument is taken that a type could refuse

- **`Html/encode` writes a name as it is given.** It escapes text and attribute values and writes an element's name and an attribute's as the `Str` each is (`curios-prelude-build/std/Html.crs`): `Html/element("p onmouseover=alert(1)", [Html/Attr/attr("x><script>alert(2)</script", "v")], [])` is written `<p onmouseover=alert(1) x><script>alert(2)</script="v">`. `decode` reads a name as a run of `is_name_char` (`curios-prelude-build/std/Html/parse.crs`), neither whitespace nor one of `<`, `>`, `/`, `=`, `"` and `'`. The fix is `/std/Html/Name`, a `Str` beside `Holds(is_name(text))` as `http/Field/Name` holds its `@token`, taken by `element`, `void`, `attr` and `flag`, so a literal's proof is discharged where it is written and `decode` builds one from what it read.
- **A `Url` built by its fields is taken wherever one read from text is.** `http/Url` (`curios-prelude-build/std/http/Url.crs`) is an open record of a `Str` host, a `Nat` port, a `Str` path and a query, and only `of_str` and `lit` check one. The renderers repair what they are handed, through `escaped`, whose documentation names text that reached a `Url` another way: a host of `example.org\r\nX-Injected: 1` at port `99999999` is written `host: example.org%0D%0AX-Injected:%201:99999999` by `Request/render`, a host no server has at a port no socket has, and `Url/to_str` writes the line break as it is. Its siblings `http/Field/Name`, `Field/Value`, `Status` and `Version` each hold their proof. The fix seals the representation: a `Url` is built by `of_str`, `lit`, `resolve` and `with_query` alone and read by `Url/scheme`, `host`, `port`, `path` and `query`, its port a `Port`, so a renderer has nothing to repair.
- **A port is any `Nat`.** `tcp/Socket/connect` and `connect_tls`, `tcp/Listener/listen`, `serve` and `serve_tls`, `tcp/resolve`, `http/Server/serve` and `serve_tls` take one, and `Url` holds one; `Url/of_str` alone refuses a port past 65535. The native host formats `host:port` and resolves the text (`resolved`, `curios-native/src/os_host.rs`), so a port of 70000 answers `not_found`, the failure of a name that resolves to nothing; this is read off the host and not run. The fix is `/std/tcp/Port`, a `Nat` below 65536 whose representation is sealed, built by `Port/of_nat(n, @ok: Holds(n < 65536))` or `Port/try_of_nat(n)` and read by `Port/to_nat`, which each of them takes.
- **A serial frame is three `Nat`s.** `Serial/Config` (`curios-prelude-build/std/Serial.crs`) holds `baud`, `data_bits` and `stop_bits` as `Nat`s, where the `serial_open` row takes a speed from 1 through 4294967295, 7 or 8 data bits and 1 or 2 stop bits, and its documentation states that the host refuses a value outside them as `other(22)`. `parity` and `flow` are inducts of their cases already. The fix states data bits and stop bits the same way, `DataBits` of `seven()` and `eight()` and `StopBits` of `one()` and `two()`; the speed stays a `Nat`, a speed being the device's to take and the host's refusal naming it.

### A contract answers less than it was asked

- **`Parse/bytes/take(n)` answers fewer bytes where fewer are left.** `Parse/run(Parse/bytes/take(4), 0x[0x1, 0x2])` succeeds with two bytes (`curios-prelude-build/std/Parse/bytes.crs`), as its documentation states, so a length-prefixed field cut short reads as a shorter field. Nothing in the tree calls it. The fix refuses where fewer than `n` are left, as `rest` is the parser that takes what remains.
- **`List/take` clamps where `List/drop` and `List/slice` take the bound.** `List/take([1, 2, 3], 10)` answers three elements, "or all of them when there are fewer". Six calls in `/std` outside its tests. The fix takes `Holds(n <= length(l))`, as `drop` does.
- **`List/zip` answers as many pairs as the shorter list holds**, where `Vec/zip` takes two vectors of one count. Of its six calls in `/std` outside its tests, five pair two lists of one count, a row and the row before it and the rows and the rows before them in `curios-prelude-build/std/Tui/render.crs`, two blocks of one height in `Frame`'s `drawn`, and a pane's parts with the shares `Constraint/distribute` hands them in `curios-prelude-build/std/Tui/Pane.crs`; and one means the cut, `curios-prelude-build/std/Tui/Pane/wave.crs` pairing each level with the one before it. The fix takes `Holds(length(a) == length(b))`: the five read `Vec/zip` over the counts their rows and blocks are typed by, `Constraint/distribute` answering its shares beside their count; and the wave folds over its levels, the one before in hand.

## Peers

- **Lean 4**, **Rocq** and **Isabelle** truncate a natural's subtraction at zero ([Lean's reference](https://lean-lang.org/doc/reference/4.28.0/Basic-Types/Natural-Numbers/)); Lean's `String.get` answered a default character off a boundary, and its strings are now indexed by a position that holds the proof ([its reference](https://lean-lang.org/doc/reference/4.25.0/Basic-Types/Strings/)), which `Str/At(s)` is already.
- **Agda** and **Idris 2** give a natural no `-`: the truncating function has its own name, `∸` ([`Data.Nat.Base`](https://www.cs.cmu.edu/~runmingl/stop/Data.Nat.Base.html)) and `minus`. **Idris 1** gave `Nat`'s `-` an automatic argument, the proof that the subtrahend is not the larger, beside that `minus` ([its prelude](https://hackage-content.haskell.org/package/idris-0.12.2/candidate/src/libs/prelude/Prelude/Nat.idr)), and its successor did not keep it.
- **SPARK**, **Dafny** and **F\*** state the bound, each over naturals that are a refinement of the integers: the difference is an integer first, and the obligation is its use as a natural ([SPARK's guide](https://docs.adacore.com/spark2014-docs/html/ug/en/getting_started.html), whose first example is `X - Y` over `Natural`).
- **Python**'s `zip` took `strict=True` after the silent cut at the shorter argument hid bugs ([PEP 618](https://peps.python.org/pep-0618/)).
- **Haskell**'s `head` and `tail` took a warning of their own only in GHC 9.8 ([`-Wx-partial`](https://gitlab.haskell.org/ghc/ghc/-/issues/24424)), after a generation of programs written over them.
- **Go**'s `encoding/json` accepts invalid UTF-8 and duplicate names in silence, "inherent consequences of the existing API" that its compatibility promise keeps, and is repaired as a second package ([its blog](https://go.dev/blog/jsonv2-exp)): a made-up answer shipped under a promise costs a second library.
- **nom**'s `take` refuses an input shorter than its count ([its documentation](https://docs.rs/nom/7.1.3/nom/bytes/complete/fn.take.html)).
- **"Parse, don't validate"** ([King](https://lexi-lambda.github.io/blog/2019/11/05/parse-don-t-validate/)) is the argument for an argument's type: a check whose result is not kept in a type is made again by every reader, or by none.

Where Curios differs from each: a bound is an erased argument the elaborator discharges from what is in scope, so the form that takes its proof costs a caller nothing where the fact is at hand. `List/get(v.list, i)` under `Holds(i < n)` of a `Vec(T, n)` checks with no proof written.

## Settled

Each decided by the user on 2026-12-06.

- **`-` on `Nat` keeps its truncation, and `Nat/pred` with it.** The difference is the least `c` with `a <= b + c`, an answer the naturals' order forces and nobody chooses, the canonical extension [A partial primitive is totalized by a canonical extension, or it states its domain](../../design/arithmetic/a-partial-primitive-is-totalized-by-a-canonical-extension-or-it-states-its-domain.md) names. A bound on the operator, `Sub` under an `Ok` as `Div` is, was prototyped over the whole library: it refused 110 of some 280 natural subtractions, 51 of them in a statement, a motive or a measure, where no bound can be handed over and the truncating function has to stay beside the operator, and none of the rest answers wrongly on an input that reaches it. It is a capability of its own, certified exactness, and no correction of an invented value.
- **`List/zip` takes its bound**, as `Nat/log2` states its domain, `Parse/bytes/take` refuses and `List/take` takes its bound: a zip of two lengths drops what it was handed, as a logarithm of zero is a chosen value by the test that keeps the difference.
- **Each argument a signature could refuse takes a type of its own**, `tcp/Port`, `Html/Name`, the sealed `Url`, `DataBits` and `StopBits`, rather than a proof beside a plain value restated at every signature and record that holds one.

## Stages

Each leaves `/std` building and its tests passing.

5. **What a signature takes.** `Html/Name`; `tcp/Port` at each signature that takes a port; `Url` sealed, its port a `Port`; the serial frame's `DataBits` and `StopBits`; `Parse/bytes/take`; `List/take`; and `List/zip`, with the five pairings of one count and the wave. Check: each probe of *What is wrong today* refused where it is written or answered as its fix states, held as a test of its subject.

## Verification and retirement

- Every probe this specification names is a test of its subject, refused or answered as its fix states.
- `/std`'s tests pass, with the compiler's over the hosts and `curios-pipeline`'s `standard::tests`.
- No row's reply is read through a default, and no site of *What is wrong today* stands.
- Then this is deleted, its number left as a gap. [`/std` invents no value where a proof belongs](../../../curios-prelude-build/README.md#std-invents-no-value-where-a-proof-belongs-and-text-is-addressed-by-position) is restated to state the rule of an argument beside the rule of an answer; the screen's decision stands as stage 4 restated it; and `documentation/language.md` and `documentation/usage.md` are restated where a signature they show moved.
