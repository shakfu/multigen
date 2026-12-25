# C: allocation rules

Status, 2026-12-25: reference counts are built for class instances (rule C, stage 1), lists (stage 2), and dicts and
sets (stage 3). Regions (R) and stack allocation (S) are proposals. This continues criterion 6 of `c-exit-criteria.md`.

## Decision

The compiler chooses the strategy per object:

| Object | Strategy | Status |
|-|-|-|
| Class instance | Reference count | built |
| List, including a row of a list or dict | Reference count | built |
| Dict or set | Reference count | built |
| Instances in a cycle | Exit; regions (R) would free those that die with a call or loop iteration | proposed |

Counting comes before regions because a long-running program passes its state around, as in `handle(state, request)`.
Rule R2 denies a region to such a function.

No setting is proposed. A user cannot declare an object's lifetime safely: a wrong declaration reads freed memory,
and checking it takes the same proof as inferring it.

## Invariants

Every strategy must keep these:

- **I1.** Nothing is freed while the program can still read it.
- **I2.** Each object is freed at most once.
- **I3.** An exception frees what a normal exit from the same scope would free.
- **I4.** If a proof fails, the object lives until exit. The program is not refused, and its output does not change.

## Current rules

| Object | Freed |
|-|-|
| String temporary | At the end of its statement (`mgen_temps`) |
| `str` local or field | On rebinding, and with its scope or instance; it copies or takes over its text |
| Class instance, list, dict or set | When its count reaches 0 (rule C) |
| Instances in a cycle, and containers in a NamedTuple | At exit |

## Rule R: regions

A region is one call of a function, or one iteration of a loop body. It has a list of the instances created while it
is the innermost open region, including those that callees create.

### When a function gets a region

Let `K` be the classes the function may instantiate, directly or through calls. All of these must hold:

- **R1.** It returns `None`, `int`, `float`, `bool` or `str`. A returned `str` is a copy.
- **R2.** No parameter's type can reach a slot of a type in `K`. A slot is a field, or an element of a list or dict.
- **R3.** It may create an instance of a class that can take part in a cycle. Otherwise counting frees everything.

R2 compares types, not data flow. It rejects some safe functions, but needs no alias analysis. It is sound because the
backend refuses the other ways out: mutable module globals, mutable class attributes and inheritance. A caught
exception keeps only its type and text.

| Function | Region? | Reason |
|-|-|-|
| `work(i: int) -> int` building a graph of `Node` | yes | |
| `build(n: int) -> Node` | no | R1; its instances join the caller's region |
| `add(g: Graph, v: int) -> None` creating a `Node`, where `Graph.nodes` is `list[Node]` | no | R2 |
| `scale(p: Point, k: int) -> int` creating a `Point` that has only `int` fields | yes | `Point` has no slot that holds a `Point` |

### When a loop body gets a region

- **L1.** Each name bound in the body and read outside it, or read in the body before it is bound, is an `int`,
  `float`, `bool` or `str`. This excludes a `prev` that keeps the last iteration's instance.
- **L2.** R2 holds for each name bound outside the body and used in it, and for the loop's iterable.
- **L3.** R1 holds for each `return` in the body.
- **L4.** R3 holds for the body.

### What the region frees

- **F1.** Every instance joins the innermost open region when it is created.
- **F2.** An instance whose count reaches 0 leaves its region first.
- **F3.** The end of the region frees each remaining instance **shallowly**: the instance, its `str` fields, and its
  containers whose count reaches 0. It does not release the instances they hold: those are in a region themselves, or
  need one count subtracted if they are outside it.
- **F4.** The region is declared before every other local of its block, so it closes after they are dropped.
- **F5.** The region is an `MGEN_OWN` entry, so a throw past it closes it (I3).

With no open region, an instance joins none, as today.

### Representation

- The instance header gains two links, previous and next, and needs a shallow free function beside the current one.
- The list is doubly linked, so F2 takes constant time. An array of instances would grow in a loop whose instances
  have owners, since freed entries leave gaps.
- Instances still come from `calloc`. A bump arena, which frees one block at once, was not chosen: owners could not
  free early, and a growing list would leave its old buffers behind. STC also fixes a container's allocator per type,
  so an arena `list[int]` would be a different C type from the one other functions accept.

## Rule S: stack allocation

An instance may be a C local when:

- **S1.** Its count stays 1: no other local, field or element stores it.
- **S2.** It is never returned.
- **S3.** The name is bound once.

This needs a `P_init(P*)` beside `P_new`. It saves one `calloc` and `free` per instance and bounds no memory, so
measure a real program first.

## Rule C: reference counting

### Stage 1: class instances (built)

Each instance starts with a header (`mgen_instance_t`): its count, and the function that frees its fields.

- **C1.** A new instance has count 1. The reference belongs to the running statement, which releases it at its end. A local,
  field or element that stores a new instance takes that reference over.
- **C2.** Each local, field and element that holds an instance has one reference. A store adds the new one before it
  releases the old. The reverse order would free the object in `x = x`.
- **C3.** A parameter borrows from its caller. One that the function rebinds becomes a local with its own reference.
- **C4.** An instance read from a field or element is held until the statement ends, if the statement calls a function that
  may drop a reference (`_releasing_functions`). A `for` target is held for the same reason, and so is the instance
  whose field the loop runs over.
- **C5.** `return` and `pop()` transfer a reference.
- **C6.** `MGEN_OWN` releases locals at scope exit, so a throw does too.
- **C7.** At 0, the instance joins a list that one loop frees. Recursion would overflow the C stack on a long chain.
- **C8.** A container of instances or lists releases its elements when it is freed.

Cycles are never freed.

### Stage 2: lists (built)

C1-C7 hold for lists as well. A list variable, field or element is a pointer to the STC value, which follows an
`mgen_instance_t` header. Every holder sees each change, so changing a list through a second name is no longer refused.

- **C9.** Every list object has one size (`MGEN_LIST_SIZE`). A dead list's memory goes to the next list, not to `free`. It
  is not returned to the system: a program keeps 40 bytes for each list alive at its peak. Elements are freed.
- **C10.** A local bound once is registered with `MGEN_KEEP`, which counts a copy of the pointer. The address of the
  local itself is not taken, so C can keep it in a register.
- **C11.** A loop holds its list if the body rebinds a name the list was read through, or may drop a reference.
- **C12.** A `for` target over a `list[str]` borrows the element's text. It copies the text if the body may change a
  `list[str]` under any name.

### Stage 3: dicts and sets (built)

C1-C8, C10 and C11 hold for dicts and sets. They have the form of a list: a pointer to a value that follows an
`mgen_instance_t` header. `dict[str, V]` now has the interface of the other dicts, so the converter has one path for all
containers. `aliasing.py` and `ownership.py` are deleted.

- **C13.** A dead dict or set goes back to `free`. C9 covers only lists, which programs make most often.
- **C14.** A loop over a set checks the set's size at each step. A change stops the program, as in CPython.
- **C15.** `x.f += g()` binds `x` and the old `x.f` before it calls `g`, if `g` may change them.

## Evidence

Measured 2026-12-25 on macOS arm64 with `-O2`: 1,000,000 iterations. A loop that allocates nothing peaks at 1.4 MB.

| Program | Peak before | Peak now |
|-|-|-|
| One instance in two lists, built in a function | 17.5 MB | 1.6 MB |
| The same, in a loop body | 17.5 MB | 1.6 MB |
| `d[i % 10] = Item(i)` | 17.5 MB | 1.5 MB |
| `d["k"] = [i, i + 1]` | 33.6 MB | 1.4 MB |
| Two nodes that hold each other | 130.0 MB | 162.2 MB |
| A list a function receives and returns | 33.6 MB | 1.5 MB |
| A `dict[str, int]` a function receives and returns | 306.5 MB | 1.1 MB |
| The same with a `dict[int, int]` or `set[int]` | refused | 1.1 MB |

The header adds 16 bytes per instance, which is why the cycle grew. A hand-edited region freed it: 1.5 MB, and 75 ms
where the program takes 46 ms.

| Program | Time before | Time now |
|-|-|-|
| 5,000,000 instances made and dropped | 71 ms | 92 ms |
| 6,000,000 method calls on listed instances | 7.7 ms | 8.3 ms |
| 300,000 trees of 15 nodes | 150 ms | 148 ms |

Lists as pointers, against inline values. Benchmarks are the seven in `tests/benchmarks/algorithms`:

| Program | Before | Now |
|-|-|-|
| The seven benchmarks, instructions | 1.00 | 0.90 to 1.02 |
| 200 generations of a 128 x 128 grid (`list[list[int]]`) | 99 ms | 99 ms |
| Quicksort of 2,000,000 ints | 190 ms | 191 ms |
| 60,000,000 method calls on listed instances | 48 ms | 37 ms |
| 10,000,000 two-element lists made and dropped | 175 ms | 212 ms |
| 300,000 trees of 15 nodes, each with a list field | 146 ms | 168 ms |
| 30,000,000 updates through two list fields, by index | 37 ms | 48 ms |

The benchmarks meet the 10% limit set for the prototype. The last three programs do not: each makes many small lists,
or reads a list field in a tight loop, which now loads one more pointer.

Dicts and sets as counted pointers, against stage 2:

| Program | Time |
|-|-|
| The seven benchmarks, instructions | 0.91x to 1.07x |
| Updates through dict fields, int-keyed dicts, sets | 1.03x to 1.05x |
| `dict[str, int]` counting | 1.00x |
| `split()` | 0.82x |
| Many small dicts and sets made and dropped | 1.25x |

## Order of work

1. Regions, if real programs leak cycles.
2. Stack allocation, if a profile shows that allocating instances matters.

## Tests

- `tests/test_c_memory.py`: peak memory must not depend on the number of iterations. `SHARED` keeps instances in state that
  outlives the loop; `REMOVED` replaces and removes rows; `SHARED_LISTS` gives lists several holders.
- `c226`-`c232`, also under ASan: instances and rows read after the program removes them.
- `c107`-`c111`, `c220`-`c222`, `c240`-`c243` and `c246`: lists with several holders.
- `c173`, `c237`, `c238`, `c244`, `c245` and `c247`-`c250`: dicts and sets with several holders. `SHARED_DICTS` in
  `test_c_memory.py` covers their memory.
- For regions: a returned instance (R1), a callee that stores into its argument (R2), `prev = node` read in the next
  iteration (L1), a cycle (F3), and a throw out of a region (F5).

## Alternatives

- A tracing collector, such as Boehm GC, frees cycles and needs fewer converter changes. It adds a dependency and pauses,
  and does not accept the programs that need shared containers.
- A fixed memory limit, as embedded targets need, is a different design: it would refuse programs whose size cannot be
  bounded.
