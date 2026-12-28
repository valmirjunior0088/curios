# A reduction's budget bounds the memory it takes

A reduction's budget bounds the steps it takes and not its memory. A total program that both checkers accept takes the memory of the machine before its budget refuses it, where the budget is what promises a compilation ends. [A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md) has one counter price "construction as well as transitions", "a value a reduction builds" at "its logical size", and a step is charged today by the arguments it takes.

**Its next step is stage 2, a design, put to the user before any of it is built.** Only a crafted program shows the growth, so what it proposes is weighed on real declarations first.

## What is wrong today

Each answer below was taken at `de57b319a`, and the first two again on 2026-12-13 at 0.17.1, where they stand but for the loop's memory.

- **A step is charged by its arguments, whatever it builds.** A β step costs a collection and a term slot for each argument (`Cost::beta`, `curios-core/src/cost.rs`, which every reducer that opens a body charges), and nothing for the body it opens. Over a `go(n, t)` that wraps `t` in a hundred constructors at each step, `pick(go(n, x))` is held equal to `1` by `refl` at 2,000 and at 20,000 steps, its peak memory growing about seven times for the ten times the steps, where the same over a body of one constructor grows about three times. At 200,000 steps it reaches the run's memory cap with no verdict, and no refusal for its budget comes first.
- **A loop whose value never grows takes memory too.** In Curios/Core, `((x: #NatType) => x(x))((x: #NatType) => x(x))` as the type of a definition's binder is refused, as it should be, its peak memory growing about three and a half times from a budget of a million units to ten million, where the same loop as a definition's body stays below the first of those at ten million. Each of its reducts is the size of the one before, so no value holds that memory, and it is taken before the definition is typed, where the walk asks of each binder's type whether it bears a proof (`stated_marks`, `curios-cert/src/certifier/stating.rs`).
- **The default budget lets a compilation hold gigabytes, and a unit weighs more in one reading than in another.** Seen on 2026-12-25 with the compiler of the branch that landed as `02c33e1d2`, by `check --budget`: `Eq()(List/length([n, ..long]), 100001)` over `let long: List(Nat) = List/range(0, 100000);` peaks at 171, 315, 475 and 724 MB as its budget ends at one, three, five and eight million units, some 80 bytes a unit, and a fold over 200,000 numbers spends the default 30 million at 2.1 GB. Two sequences taken apart, a match on `e: At(Bytes/replicate(n + 100000, x))` over `induct At: (b: Bytes) -> Type | at(m: Nat, y: Byte): (Bytes/replicate(m + 100000, y)) end`, peaks at 277, 475 and 596 MB as its budget ends at one, two and three million, some 170 bytes a unit, and is accepted under five million at 746 MB. By reading, each rest of the two is kept there twice until the declaration ends, as a pair unified (`Unifier::unified`, `curios-analysis/src/invert.rs`) and as a key with its reduct in the checker's tables. So a machine that has less than the default budget may hold loses the process, where [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) has the compilation end refused.
- **What holds the memory is not known.** The value where it grows, the tables that remember each step, or terms still held: no reading tells them apart yet, and a charge for what a step builds may bound the first alone.
- **A hypothesis that is never true takes the budget in memory.** Under `p: Holds(down(n))`, `down` being `match 0 < n | true => down(n - 1) | false => false end`, a bound that has nothing to do with `p` is refused for its budget, whether it holds or not, at some 2 GB for each million units: [A question that only helps ends no program](206-a-question-that-only-helps-ends-no-program.md) has the program and its readings. That is over ten times what a unit weighs in the readings above, so at the default budget it would take the memory of most machines before any refusal. That specification ends this program for a bound that holds, and leaves what a unit may weigh.

## How peers answer it

- **Lean 4** counts allocations and not steps: "A heartbeat is number of (small) memory allocations (in thousands)" ([`CoreM.lean`](https://github.com/leanprover/lean4/blob/master/src/Lean/CoreM.lean)), raised by its runtime where it allocates and checked where the kernel and the elaborator check the stack ([`interrupt.h`](https://github.com/leanprover/lean4/blob/master/src/runtime/interrupt.h)). It bounds what a reduction builds by construction, and says nothing of the size of one large allocation. Its figure is the implementation's, so a compiler that allocates less accepts more.
- **To adopt, where the design bears it:** the charge where a node is made, which no rule can forget to price. **To avoid:** a unit that moves with the allocator, which the budget's promise of one verdict on every machine rules out.

## Stage 2: a design for charging what a step builds

A bounded investigation in a scratch tree. Nothing lands from it. It ends in a design, or in the reason there is none.

- **The question.** What does a step that opens a body pay for what the body builds, and where is it charged: at the step, by the body's size, or where a node is made?
- **First, what holds the memory.** A profile of the loop above, which needs no library and builds nothing, and then of the program that builds, says whether it is the value or the tables, since a charge on construction does nothing for a table that grows.
- **A node is made at three places**, `Term::from`, `Term::rebuilt` and `Term::respelled` (`curios-core/src/term.rs`), so a charge where a node is made has three sites to stand at, and what it would come to can be counted before anything is designed, by a count of the thread's beside the one `looks` keeps. What it has to settle is that a count of nodes made is of the strategy that made them: a memo's hit makes none and the two checkers reduce apart, where a step's charge is of the step.
- **Limits.** The unit stays machine-independent. No declaration of `/std` or of the test programs is refused at the default budget, or the default is set again with the user. Both checkers charge alike.
- **Evidence.** The loop and the program above at three sizes, the heaviest declarations `/std` holds, and the consumption each candidate gives them.

## Stage 3: build it, and hold it by a program that builds

The design is built. A program whose every step builds a large value is a measurement of the bench, read in budget units and in peak memory.

**Check.** The program above is refused for its budget at a size its memory stays bounded at, in both checkers, and the measurement's record is filed as the bench files one.
