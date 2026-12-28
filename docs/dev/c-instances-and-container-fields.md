# C: container fields and lists of class instances

Status: option B chosen, 2026-12-21. Stage 1 (instances by reference) is done: `c109`, `c112`
and `c113` are accepted, `c167` and `c168` check the shared forms. Stage 2 (container fields) is
done: `c169`-`c171` check field operations, and `c172`-`c176` the refused aliasing forms; see
"Stage 2 notes". Stage 3 (lists and dicts of instances) is done: `c114`, `c189` and `c190` are
accepted, `c191`-`c196` refused; see "Stage 3 notes". Option C is built (2026-12-25): the alias refusals that the notes
below describe are gone, and `aliasing.py` is deleted. See `c-allocation.md`, rule C stages 2 and 3.

## Problem

Two forms real programs use are refused by the C backend:

- A container field: `self.items: list[Item] = []`.
- A list (or dict value) of class instances: `ps: list[P]`, `ps.append(P(1))` (`c114`).

Both are cheap to emit as text. The question is which semantics the emitted C has. Python
binds names to objects, so every name, field and element that holds an instance or a container
refers to the same object. Whatever C model is chosen must reproduce that, or refuse the
programs where the difference shows.

## Current model

| Value | C representation | Shared on assignment? |
|-|-|-|
| class instance | struct by value; methods take `P*` | no: `b = a` copies |
| dataclass, NamedTuple | struct by value | no |
| `list[T]` | STC `vec_T` header by value; buffer on the heap | header copied, buffer shared |
| `set[T]`, `dict[int, V]` | STC header by value | header copied |
| `dict[str, V]` | runtime map, held by pointer | yes, as in Python |

- A parameter the callee mutates is passed by pointer (`grow(vec_int* xs__ref)`).
- Where a copy would diverge from Python, `backends/c/aliasing.py` refuses the function
  (`c107`-`c113`, `c115`). Examples: `ys = xs; ys.append(1)`, `b = a; b.bump()`, a
  constructor that stores its argument.
- Nothing is freed. Containers, instances and most strings live until exit. Leak detection is
  off in `make test-c-sanitize` (criterion 6).

## Requirements

1. Criterion 1 still holds: an accepted program matches CPython, or is refused.
2. These patterns translate:
   - `for p in ps: p.x += 1`, and `p = ps[i]; p.x = 0`;
   - `self.items.append(x)` inside a method;
   - `b = Box(p); p.x = 9; b.p.x`, a stored reference (`c112`);
   - `a = b; b.bump(); a.n`, a second name (`c113`).
3. No new external dependency, as the backend uses only the C runtime and STC.

## Options

### A. Keep value semantics; extend the aliasing refusals

- Container fields are headers inside the struct. A list of instances is `vec_P` of structs.
- Every pattern in requirement 2 copies a struct, so each is refused or needs a borrow
  analysis. `for p in ps: p.x += 1` could bind `p` as a pointer into the buffer, but only
  while nothing resizes `ps`. The same analysis is needed for `p = ps[i]`.
- `vec_P` must be declared after `struct P`, which needs a reorder of the STC declarations.
- Cost: the smallest change to code generation. Most of requirement 2 stays refused, so the
  forms you named would still mostly be rejected.

### B. Class instances by reference; containers unchanged (recommended)

- `P(...)` allocates on the heap and yields `P*`. Locals, parameters, returns, fields and
  elements hold `P*`. Assignment copies the pointer, as Python does.
- A list of instances is `vec_P_ptr`, a vec of pointers. It needs only the forward
  `typedef struct P P;` that is already emitted, so the ordering problem goes away.
- Container fields are headers inside the heap struct. `self->items` has one address for the
  instance's lifetime, so `self.items.append(x)` mutates in place.
- `c112` and `c113` become accepted. The aliasing pass keeps its list, set and dict rules
  (`c107`-`c111`) and drops the struct rules.
- Dataclasses: mutable, so by reference too. `==` keeps comparing fields through the pointers.
- NamedTuples stay by value: they are immutable, so a copy cannot diverge.
- Cost: every struct path in the converter changes. `converter.py` has 42 references to
  `defined_structs`, `_struct_of` and `_holds_struct`, plus `P_new`, struct returns and comparisons.

### C. Reference semantics for containers as well

- Lists, sets and int-keyed dicts become heap handles, as str-keyed dicts already are.
- This removes the remaining aliasing refusals (`c107`-`c111`, `c115`).
- Cost: it changes every container path, roughly the whole converter. It can follow B later
  and does not block it.

### Recommendation

B, staged:

1. Instances by reference. Measure: `c112` and `c113` flip to accepted; no other fixture changes.
2. Container fields, within the heap struct.
3. Lists and dict values of instances, as vectors of pointers.

C stays a separate decision, taken when the remaining aliasing refusals are measured against
real programs.

## Stage 2 notes

- A container field must be annotated. Its header is in the heap instance, so every name for the
  instance reaches one list.
- A field can still be copied: `ys = b.items`, `return self.items`, a constructor storing its
  argument. The alias check treats a field as a path under its instance. A method or function
  that resizes a field counts as changing the instance; `_mutated_struct_params` records it.
- A capture event (a call that may store or return an argument) adds the container fields of
  each instance among its sources. It does so only when two sources reach containers; otherwise
  every `b.first()` would mark `b`'s fields as aliases of each other.
- A NamedTuple is a C value, so a container field in one is refused (`c173`).
- `f(xs, xs)` passed a pointer and a copied header for one list. This predates stage 2. A call
  is refused when a copied argument overlaps another argument the callee changes (`c174`, `c175`).

## Stage 3 notes

- `list[P]`, `dict[int, P]` and `dict[str, P]` are `vec_P_ptr`, an insertion-ordered map with `P*` values,
  and the runtime str map instantiated with `P*`. The struct typedefs now precede the container
  declarations; a pointer element needs no struct definition, so no ordering cycle arises.
- Elements are pointers, so binding one (`q = ps[0]`) is not a copy. The list header still is: `qs = ps`
  followed by a resize stays refused, as `c107`.
- Stage 2's alias check compared field paths, so `ys = a.items` then `b.items.append(1)` with `b = a`
  printed a stale length (`c191`). Lists of instances add more names for one instance (`ps[0]`, a loop
  target). The check now reduces a path to (class of its deepest instance, rest) and treats equal
  reductions as one object; a call changing an instance of `A` changes every field `A` reaches.
- Stores of a scalar or instance pointer no longer make a call capturing: neither can be split by a copy.
- Excluded: `in`, `index`, `count`, `remove` (they need `==`: identity for a class, fields for a
  dataclass), sets of instances, containers of NamedTuples, printing instances.

## Freeing instances

Python frees an object when it becomes unreachable. Without `__del__`, which is not supported,
the timing is not observable in output. Memory use is.

Superseded (2026-12-25): instances count their references. See `c-allocation.md`. The options considered first:

| Policy | Output | Memory | Cost |
|-|-|-|-|
| Never free (current practice for containers) | matches | grows with every allocation | none |
| Reference counting in generated code | matches | freed when unreachable; cycles leak | an increment and decrement at every store, return and scope exit; error-prone in `try` unwinding |
| Arena per program, freed at exit | matches | same as never free | small |

Recommendation: never free in stages 1-3, recorded under criterion 6 with the container leaks.
Reference counting is the only policy that bounds memory. It belongs with the container and
string leak work, so one ownership scheme covers all three.

## Out of scope here

- Inheritance, added later: see `inheritance.py`.
- Printing an instance. Python prints `<__main__.P object at 0x...>`, an address, so this
  stays refused. A dataclass repr is deterministic and can follow stage 3.
- `sort()` of a list of instances, which needs `key=`.

## Tests

- Fixtures, per stage: each pattern in requirement 2, a container field mutated through a method
  and through a second name for the instance, a list of instances iterated, indexed, grown and
  passed to a function, and instances in a dict value.
- `c112` and `c113` move from `REFUSED` to accepted.
- `make test-c-matrix`: add slot contexts "field of an instance" and "element of a list of
  instances" to the `flow` suite.
- `make test-c-sanitize` on every new fixture, with leak detection off as today.

## Alternative framing

Programs built around object graphs may fit C++ (shared pointers) or Rust better than C. The C
backend could refuse classes with container fields and send users to those backends. Against
this: serial hardening has frozen the other backends until C is done, so this would leave the
forms unsupported everywhere for now.

## Questions for review

1. Option B over A: accept the converter-wide change to struct handling?
2. Never free instances for now, with leaks tracked under criterion 6?
3. NamedTuples stay by value: agreed? Reversed on 2026-12-28: nothing could free what their fields hold.
