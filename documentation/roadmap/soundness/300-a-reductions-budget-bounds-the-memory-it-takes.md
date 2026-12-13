# A reduction's budget bounds the memory it takes

A reduction's budget bounds the steps it takes and not its memory. A total program that both checkers accept takes the memory of the machine before its budget refuses it, where the budget is what promises a compilation ends. [A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md) has one counter price "construction as well as transitions", "a value a reduction builds" at "its logical size", and a step is charged today by the arguments it takes. The default budget's floor names no record.

**Its next step is stage 2, a design, put to the user before any of it is built.** Only a crafted program shows the growth, so what it proposes is weighed on real declarations first.

## What is wrong today

Each answer below was taken at `de57b319a`, and the first two again on 2026-12-13 at 0.17.1, where they stand but for the loop's memory.

- **A step is charged by its arguments, whatever it builds.** A β step costs a collection and a term slot for each argument (`Cost::beta`, `curios-core/src/cost.rs`, which every reducer that opens a body charges), and nothing for the body it opens. Over a `go(n, t)` that wraps `t` in a hundred constructors at each step, `pick(go(n, x))` is held equal to `1` by `refl` at 2,000 and at 20,000 steps, the process standing near 0.3 GB and 2.0 GB at its peak, where the same over a body of one constructor stands near 0.1 GB and 0.3 GB. At 200,000 steps it reaches a cap of 6 GB with no verdict, and no refusal for its budget comes first.
- **A loop whose value never grows takes memory too.** In Curios/Core, `((x: #NatType) => x(x))((x: #NatType) => x(x))` as the type of a definition's binder is refused, as it should be, with the process standing near 0.25 GB at a budget of a million units and 0.87 GB at ten million; the same loop as a definition's body stays under 0.2 GB at ten. Each of its reducts is the size of the one before, so no value holds that memory, and it is taken before the definition is typed, where the walk asks of each binder's type whether it bears a proof (`stated_marks`, `curios-cert/src/certifier/stating.rs`).
- **What holds the memory is not known.** The value where it grows, the tables that remember each step, or terms still held: no reading tells them apart yet, and a charge for what a step builds may bound the first alone.
- **The default budget's margin is under a third of what its documentation says it keeps.** `DEFAULT_BUDGET`'s documentation (`curios-elab/src/context.rs`) sets it against 941 213 units on the elaborator and 996 964 on the certifier, taken at `dd1c5dea6`, calls thirty million a thirtyfold margin over the heavier, and states the constant is chosen to keep roughly ten over the worst real declaration. The records read more: `/std`'s heaviest judgment spends 5 744 207 units on the elaborator at `9d9d16266` (`std_memo_census`) and 10 268 712 on the certifier at `db098b2a5` (`stored_prelude_measurements`), so the margin over the heavier is under three. The same documentation says that a default of six million, which would refuse `Nat/shl(1, 400000000)` outright, leaves the prelude's floor "a fraction of the margin the constant keeps", where it would refuse `/std` itself.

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

## Stage 4: the default budget's margin is the one its records leave

The certifier's figure is taken again at the commit the elaborator's was, the default is kept or set again with the user by the margin the two leave, and its documentation cites the two measurements and states that margin.

**Check.** The documentation names each measurement whose record holds a figure it states, and the margin it claims is the one the records leave.
