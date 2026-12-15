# A delivered tree is hashed once a command

**Not refined yet.** The cabinet answers for a delivered tree by hashing it wherever the graph locates it ([`curios-package`'s README](../../../curios-package/README.md#a-pin-is-derived-by-one-command-and-checked-everywhere-else)), and a command locates each tree about three times: `Cabinet::tree` (`curios-package/src/cabinet.rs`) is asked by `Walk::point` (`graph.rs`) for each walk in order, and by `curate`'s walk, which the link reads again for its providers. One hash a tree a command holds the rule as well.

**What it costs.** Each hash reads every file of the tree, so a command reads each delivered tree about three times over before it compiles anything, and over a large one that is most of what `run` of a program already built takes. Retaken by timing `run` of a built program, `check` and `curate` with nothing to fetch, three times each, over a project pinning one delivered tree of 4,000 small files; a time, which moves from run to run.

**What it waits on.** A design for what the walks of one command share: a governing root is opened anew where a program's graph is walked again to link it, and the `wonder` server answers many requests in one process, where a tree edited between two of them is hashed again. Its check is the count of hashes a command takes, one for each delivered tree it locates, which repeats.
