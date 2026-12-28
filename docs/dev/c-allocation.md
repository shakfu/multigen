# C: allocation rules

Status, 2026-12-26: reference counts are built for class instances (rule C, stage 1), lists (stage 2), and dicts and
sets (stage 3), and a collector frees cycles (stage 4). Stack allocation (S) is a proposal. This continues
criterion 6 of `c-exit-criteria.md`.

## Decision

The compiler chooses the strategy per object:

| Object | Strategy | Status |
|-|-|-|
| Class instance | Reference count | built |
| List, including a row of a list or dict | Reference count | built |
| Dict or set | Reference count | built |
| Instances in a cycle | Trial deletion over the counts | built |

Regions were the first proposal for cycles: free what a call or loop iteration created when it ends. They cannot help a
long-running program. `handle(state, request)` may store what it creates in `state`, so the proof fails there.
The collector needs no proof, and reuses the counts.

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
| Instances in a cycle | When the collector runs (stage 4) |

A `str` variable or field that the program indexes, measures or grows has an `mgen_text_t` beside it: length, last
position read, and capacity. Two rules keep it correct:

- Only a store to that variable or field changes its text, and each store clears the record (`_forget_text`).
- `s += x` grows the text in place. No other name can see this, because each owner has its own copy.

## Rule S: stack allocation

An instance may be a C local when:

- **S1.** Its count stays 1: no other local, field or element stores it.
- **S2.** It is never returned.
- **S3.** The name is bound once.

This needs a `P_init(P*)` beside `P_new`. It saves about 4 ns per instance and bounds no memory, so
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
- **C8a.** The memory of a dead object goes to the next object of the same size (`mgen_pools`), whatever its class. It is
  not returned to the system, so a program keeps the peak of each size. Objects over 256 bytes, and the elements of a
  list, dict or set, go to `free`. With AddressSanitizer all of them do: reuse would hide a read of a dead object.

### Stage 2: lists (built)

C1-C7 hold for lists as well. A list variable, field or element is a pointer to the STC value, which follows an
`mgen_instance_t` header. Every holder sees each change, so changing a list through a second name is no longer refused.

- **C10.** A local bound once is registered with `MGEN_KEEP`, which counts a copy of the pointer. The address of the
  local itself is not taken, so C can keep it in a register.
- **C11.** A loop holds its list if the body rebinds a name the list was read through, or may drop a reference.
- **C12.** A `for` target over a `list[str]` borrows the element's text. It copies the text if the body may change a
  `list[str]` under any name.

### Stage 3: dicts and sets (built)

C1-C8, C10 and C11 hold for dicts and sets. They have the form of a list: a pointer to a value that follows an
`mgen_instance_t` header. `dict[str, V]` now has the interface of the other dicts, so the converter has one path for all
containers. `aliasing.py` and `ownership.py` are deleted.

- **C14.** A loop over a set checks the set's size at each step. A change stops the program, as in CPython.
- **C15.** `x.f += g()` binds `x` and the old `x.f` before it calls `g`, if `g` may change them.

### Stage 4: cycles (built)

A count never reaches 0 in a cycle. `multigen_cycles.c` finds those objects by trial deletion, as CPython's `gc` does:
it subtracts the references found inside a set of objects from each count. An object with a remainder is held from
outside. Whatever no such object leads to is garbage. This is safe for any set, so the collector works on small ones:
new instances, and suspects among the old ones.

- **C16.** Only a class whose fields can lead back to its own type takes part, directly or through a list or dict. Its
  instances join a list, which costs 24 bytes each. Other classes and programs pay nothing.
- **C17.** After every 1,000 new instances, those still alive are checked in one step. A batch skips the check if the number
  of instances did not grow, or if earlier checks found little.
- **C17a.** A round looks through the old instances. It starts when their number has doubled since the last round, so its
  cost is a constant per instance made. It follows 2,048 references after every 128 new instances.
- **C17b.** The program runs between two slices and needs no write barrier. A round only names suspects. It misses no object
  that was garbage when it began, as the program cannot reach garbage to change it. Each group of suspects is then
  checked exactly, in one step, before it is freed.
- **C18.** Locals and temporaries are not listed anywhere. Each holds a count, so it shows as a reference from outside.
  A parameter borrows from a caller that holds one.
- **C19.** A reference the traversal misses keeps an object alive. An omission leaks; it cannot free early.
- **C20.** A check keeps 48 bytes for each object of the largest set so far.
- **C21.** The program stops for each slice, 0.01 to 0.1 ms. Two cases take longer: a list or dict in a field is read in one
  step, and a dead structure whose objects all lead to each other is checked and freed in one step.

A second thread was the alternative. It needs atomic counts and a write barrier, so every program would pay for it.

The limit counts instances, not bytes. 1,000 dead cycles that each hold a large list stay until the next collection.

## Evidence

Measured 2026-12-25 on macOS arm64 with `-O2`: 1,000,000 iterations. A loop that allocates nothing peaks at 1.4 MB.

| Program | Peak before | Peak now |
|-|-|-|
| One instance in two lists, built in a function | 17.5 MB | 1.6 MB |
| The same, in a loop body | 17.5 MB | 1.6 MB |
| `d[i % 10] = Item(i)` | 17.5 MB | 1.5 MB |
| `d["k"] = [i, i + 1]` | 33.6 MB | 1.4 MB |
| Two nodes that hold each other | 130.0 MB | 1.6 MB |
| A list a function receives and returns | 33.6 MB | 1.5 MB |
| A `dict[str, int]` a function receives and returns | 306.5 MB | 1.1 MB |
| The same with a `dict[int, int]` or `set[int]` | refused | 1.1 MB |

The collector, measured 2026-12-26 on the same machine against stage 3. `Node` has an `int` and a `Node` field:

| Program | Before | Now |
|-|-|-|
| 1,000,000 pairs that hold each other: time | 22 ms | 60 ms |
| The same: peak | 65.7 MB | 1.6 MB |
| 3,000,000 dead cycles while 100,000 instances live: time | 43 ms | 142 ms |
| The same: peak | 102.0 MB | 21.7 MB |
| The same with 1,000,000 live: peak | 140.2 MB | 190.8 MB |
| 300,000 trees of 15 nodes, no cycle: time | 170 ms | 181 ms |
| The seven benchmarks, instructions | 1.00 | 0.96 to 1.00 |

The collector in slices, measured 2026-12-27 against the one above, which checked every instance in one step:

| Program | Longest pause before | Now | Time |
|-|-|-|-|
| 2,000,000 dead pairs, 10,000 instances live | 0.4 ms | 0.1 ms | 0.64x |
| The same, 100,000 live | 4.2 ms | 0.2 ms | 0.64x |
| The same, 1,000,000 live | 52 ms | 0.1 ms | 0.73x |
| A linked list that grows to 3,000,000 | 42 ms | 0.1 ms | 0.79x |
| A tree of 1,000,000 nodes, then temporary nodes | 11 ms | 0.1 ms | 1.07x |
| 200,000 nodes, replaced at random | 4 ms | 1.5 ms | 1.11x |
| A field that lists 1,000,000 nodes | 13 ms | 2.3 ms | 1.06x |
| Three dead rings of 1,000,000 nodes | 44 ms | 32 ms | 1.06x |
| Trees that die at once, no cycle | none | none | 1.00x |

The peak with 1,000,000 live instances fell from 211 MB to 66 MB. The random replacement is slower because of the 8 bytes
that C16 added: the old collector is as slow with an instance of that size.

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

Reuse of dead objects (C8a), measured 2026-12-28 against `calloc` and `free` for all but lists:

| Program | Before | Now |
|-|-|-|
| 20,000,000 `NamedTuple` values made and dropped | 369 ms | 101 ms |
| The same with a class that has two floats | 359 ms | 92 ms |
| The same with a returned `tuple[int, int]` | 370 ms | 100 ms |
| 20,000,000 calls that return `int \| None` | 283 ms | 74 ms |
| 400,000 trees of 15 nodes | 166 ms | 91 ms |
| 12 trees of 524,287 nodes | 246 ms | 140 ms |
| 2,000,000 pairs that hold each other | 123 ms | 67 ms |
| 2,000,000 small dicts and sets | 281 ms | 227 ms |
| Small lists | 240 ms | 241 ms |
| 1,000,000 objects of each of three sizes in turn, then strings: peak | 216 MB | 243 MB |

The last row is the cost. A limit of 1,024 dead objects for each size avoids it, but making 300,000 rows of a
`list[list[int]]` ten times then takes 131 ms, not 75 ms.

## Order of work

1. Stack allocation, if a profile shows that allocating instances matters.
2. Freeing a dead structure in slices, if a real program cannot accept the second case of C21.

## Tests

- `tests/test_c_memory.py`: peak memory must not depend on the number of iterations. `SHARED` keeps instances in state that
  outlives the loop; `REMOVED` replaces and removes rows; `SHARED_LISTS` gives lists several holders.
- `c226`-`c232`, also under ASan: instances and rows read after the program removes them.
- `c107`-`c111`, `c220`-`c222`, `c240`-`c243` and `c246`: lists with several holders.
- `c173`, `c237`, `c238`, `c244`, `c245` and `c247`-`c250`: dicts and sets with several holders. `SHARED_DICTS` in
  `test_c_memory.py` covers their memory.
- `c274` and `CYCLES` in `test_c_memory.py`: cycles through a field, a list and both kinds of dict. The sanitizer run builds
  every fixture with `MGEN_CYCLE_LIMIT=0`, which collects before most new instances. `c420` changes a graph at random, and also runs with slices of one reference.

## Alternatives

- A tracing collector, such as Boehm GC, replaces the counts. It adds a dependency, and frees acyclic garbage late.
- A fixed memory limit, as embedded targets need, is a different design: it would refuse programs whose size cannot be
  bounded.
