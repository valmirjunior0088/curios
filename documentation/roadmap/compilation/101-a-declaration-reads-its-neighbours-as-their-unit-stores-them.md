# A declaration reads its neighbours as their unit stores them

[A stored unit is a baseline for an item-level recompile](../../design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md) holds that a unit compiled over a baseline is stored as the index a whole compile of the same text stores, and [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) that what is published is what a baseline holds. It is not: a whole compile hands a reader each neighbour as it was zonked, under its positions and with the sharing its elaboration happened to build, and a restored unit hands the same neighbour consed whole in one table, under no position. The elaborator takes shortcuts on two terms being one allocation, so the two forms elaborate the reader along two paths, and though it comes to the same terms it files another record. Its next step is a delivery, stage 1.

## What is wrong today

- The bench's `std_recompile_reproduction` at `2788f1aec`, one sitting: under the hub edit, `/std/Bool/not` respelled, 10 of the library's 3,312 records are named apart, each stored otherwise in what its declaration asked — `/std/Cli/check/field_problems`, `/std/Cli/check/own`, `/std/Io/all`, `/std/Map/internal/Node/canonical`, `/std/Map/internal/Node/parted_above`, `/std/Map/internal/Node/remove`, `/std/Map/try_get/inserted_all`, `/std/Str/Valid/begins`, `/std/Vec/append` and `/std/http/Request/with_header` — and the leaf edit stores one unit. `std_replay_census` reads 38 declarations that ask otherwise elaborated alone over the archive (`xbench/records/std_replay_census/01.toml`), and counts no place.
- Probed at `942b35e37`: each of the ten named there, elaborated alone over the library compiled in the same process and held in hand, asks what its whole compile asked and files its places in the same order; over that unit stored and restored (`Unit::stored`, `Unit::restored`) the differences return, declaration for declaration. What a reader is handed is the whole of the cause.
- A whole compile asks more, and in another order. The walk that pairs two terms' universe levels (`curios-core/src/term.rs`, "Where `self` and `other` differ in nothing but universe levels") skips a pair that is one allocation and asks the families of every instance it passes otherwise (`impl Families for Context`, `curios-elab/src/universes/variance.rs`), so two equal subterms a restored unit holds once ask nothing, and the same two built apart ask for a definition's `Variances` and a family's `Induct` and `Struct`.
- A place is filed in another order. A list literal with a spread, `[f.long, ..f.aliases]`, checked against a type that already reduces to a list type elaborates its element-type slot first, which the lowering places at the literal (`elaborate_intrinsic`, `curios-elab/src/elaborate/intrinsic.rs`; `element_type`, `curios-module/src/into_core/lowerer.rs`), and its operands first otherwise: which it meets follows the order its metavariables were solved in, which follows the shortcuts above.
- A unit hands out more than its items: a former's, a constructor's and a recursive member's terms are built the first time they are asked for and kept with its places (`Places::made`, `Places::member`, `curios-core/src/places.rs`), where a whole compile binds them as the item is published.
- No answer is wrong and no verdict rests on a trace. The larger record over-records and the smaller rests on identity; what is lost is reuse, a unit compiled over a restored baseline being filed under another index than its whole compile, and one text filing two contents at one address.

## Known

- Tried at `2788f1aec` in a copy of the change not checked in: every finished item and the registry entries it declares consed in one table of the unit's compile, under no position, as they are published (`Context::publish`), the entries `decide_polarities` writes back with their vectors consed with them (`curios-elab/src/positivity.rs`), and the table seeded with the baseline's module before a unit is compiled over one. `std_recompile_reproduction` then names no record apart under either edit; without the write-back, two remain, `field_problems` and `with_header`, which read a record's field types.
- With that change `curios-elab`'s, `curios-pipeline`'s and `curios`'s suites pass unmoved, 3,367 tests.
- Consing the library's whole module takes 42 to 52 ms (`xbench/records/std_image_division/00.toml`, `a filing's steps/consing the elaborated module`), nothing beside its whole compile. Seeding the table with a baseline's whole module costs that on every compile over one, a third of a leaf edit's 153 to 156 ms (`xbench/records/std_recompile_census/00.toml`, `leaf/recompile`), and reads what the edit never reached, against [A compile costs what it reads](../../design/compilation/a-compile-costs-what-it-reads.md): the seed is the trial's, and a kept declaration passes through the table as it is first read.

## Open

- Where a kept declaration passes through the table: published to the context from its baseline the first time a door reads it, its signature, its body and its entries bound consed as an elaborated item's are, or consed behind the scope's own doors. A baseline held in hand, a session's last unit, is positioned and unconsed, and is read the same way.
- Whether a filing takes the table its compile published through, the module then consed once.
- Whether a unit in scope, a predecessor, is read through the table: both compiles read the same restored unit, so nothing here needs it.

## Stages

1. `std_replay_census` compares a replayed declaration's record whole, its trace and the places it settled, and counts each that is filed otherwise; a sitting at the commit before stage 2 is the figure the rest is held to.
2. An item is published through the unit's table: its terms and its entries as `Context::publish` binds them, and every entry written back after. Check: a unit of a record and a reader of its field in a list literal with a spread, compiled whole and over itself restored with the reader edited, is stored alike, mutation-checked against the write-back.
3. A kept declaration is read through the table, as the first open question settles, a baseline restored and one held in hand alike. Check: `std_recompile_reproduction` names none apart, a leaf edit's `std_recompile_census` reads no more than before, and the census of stage 1 reads none.
4. A filing takes the compile's table, where the second open question says so.

## Verification and retirement

`std_recompile_reproduction` names no record apart under the leaf and the hub, `std_replay_census` reads no declaration filed otherwise, and the pipeline's suites hold a unit compiled over a restored baseline to its whole compile. The two decisions it opens with keep their sentences, now true of the code, the entry in `000-findings.md` it was lifted from is gone, and this file is deleted.
