# C backend: exit criteria

C is the first backend in the serial hardening plan. Other backends are frozen:
no new features, but their tests keep running and regressions are fixed.
A frozen backend's `KNOWN_FAILURES` entries may not grow.

C is done when every criterion below holds.

## Prerequisites: semantic contracts

These decisions apply to every backend. Settle them before C work fixes their behaviour.

- ~~**Integer overflow.**~~ Decided: `int` is 64-bit; a result beyond it stops the program
  (`docs/dev/semantic-contracts.md`). C conforms (`c29`-`c42`).
- ~~**Dict and set iteration order.**~~ Decided (`docs/dev/semantic-contracts.md`): dicts iterate in insertion order; a set loop
  is accepted only when its result does not depend on order, otherwise refused
  (`c24_dict_insertion_order`, `c26_set_loop_order_free`, `c27_set_loop_order_dependent`).
- ~~**A value whose type differs from the declared type.**~~ Decided: refused
  (`docs/dev/semantic-contracts.md`). C conforms (`c116`-`c143`).
- ~~**`break` and `continue`.**~~ C translates them, including inside `try` and `with` (`c43`, `c44`).
- ~~**Operations that raise.**~~ Audited for C (`c46`-`c49`): `//`, `%`, `/`, `**`, indexing, list
  stores, dict keys, `pop`, `min`, `int()` raise as CPython does. The SIGFPE note in
  `static_profile.py` is stale for C; `strict-static` still excludes exceptions for all backends.
  The `math` functions follow CPython's domain and range errors (`c50`-`c52`).

- ~~**Evaluation order.**~~ Operands and arguments run left to right, as in Python, wherever one has an
  effect that shows (`effects.py`, `c199`, `c204`). `tests/right_to_left.py` rewrites the C so that call
  arguments run right to left; `MULTIGEN_RIGHT_TO_LEFT=1` checks every probe that way. Not kept: which of two
  exceptions is raised first when both operands raise, as in `f(1 // 0, xs[9])`.

## Criteria

1. **No wrong answers.** If the `c` profile accepts a program, the program builds.
   Its stdout and exit status then match CPython's.
   Anything else must be refused, with a diagnostic, before code is generated.
2. ~~**The C profile is the default for `--target c`.**~~ Done: `convert`, `build` and
   `PipelineConfig` use the `c` profile for C unless another is named.
3. **Every accepted sub-form has a differential fixture.** This means each row the `c` profile
   accepts in `docs/supported_syntax.md`, and each form named in that row's notes.
   One capability probe per feature is not enough: see the evidence below.
   Progress: `c76`-`c92` give each accepted row a combined fixture (2026-12-18). The forms the notes
   name are covered by `c17` (format specs), `c07`, `c18`, `c97`, `c98` (`with`), `c96` (two `for`
   clauses), `c99` (conversion flags) and `c94`, `c95` (`TypeVar`). The `generics` row is measured on
   subscripted annotations, which every fixture uses.
   Type flow: `make test-c-matrix` (suite `flow`) stores each value type and form (literal, variable, call,
   field, subscript, expression) in each slot type through 15 contexts, 1364 programs. Its first run
   (2026-12-20) found 287 accepted programs that failed to build or printed wrong output, all where
   the value's type differed from the slot's. None remain.
   Operations: suite `ops` applies each operator, builtin and method to operands of each type and
   form, 5500 programs. Its first run found 994 failing programs: ill-typed `str` operands, bool
   bitwise results, `bool()`, bound f-strings, `len` of a literal, list comparison. None remain.
4. ~~**Zero known failures.**~~ Done (2026-12-22): no `"c"` entries in `KNOWN_FAILURES` in
   `tests/test_compilation.py`, and `tests/test_c_differential_probes.py` has an empty `KNOWN_FAILURES`.
5. **Every C item in `TODO.md` is closed,** either fixed or turned into a validation refusal. Refused
   forms are feature requests, listed under "C: refused forms"; they do not block this criterion.
6. **The sanitizers run clean, and memory does not grow with loop iterations.** ASan and UBSan over the
   C differential corpus report nothing; `make test-c-sanitize` runs them, with leak detection off
   (Apple clang on arm64 has no LeakSanitizer). A string, container or instance that dies within a loop
   iteration is freed in it, so peak memory does not grow with the iteration count. Done (2026-12-25) for
   strings, and for class instances, lists, dicts and sets, which count their references (`c198`, `c201`-`c204`,
   `c226`-`c232`, `c240`-`c242`, `c247`-`c250`, `tests/test_c_memory.py`). Done (2026-12-26) for instances in a cycle
   (`c274`) and for what the fields of a NamedTuple hold (`c681`).
   `c-allocation.md` has the rules.

## Evidence (2026-12-18)

Seven probes cover constructs with no C differential fixture. They ran through
`MultiGenPipeline(target_language="c", build_mode=DIRECT)`. One of the seven passes.

| Probe | `c` profile | Result |
|-|-|-|
| `for k, v in d.items()`, dict comprehension over `.items()` | accepts | pass |
| f-string specs `.2f d x X o e %` | accepts | **wrong output**: `{0.25:%}` prints `%`, want `25.000000%`. Also `{2**40:d}` prints `0`. Fixed. |
| `with open(...)` then `f.write`, `g.read()` | accepts | build fails: `f_write`, `g_read` undeclared. Fixed. |
| `set[str]` with `add` and `in` | accepts | build fails: elements typed `set_int_key`. Fixed. |
| `str.startswith` | accepts | generation refuses: unsupported string method |
| `class Dog(Animal)` with `super().__init__` | accepts | generation refuses: `super()`. Fixed: single inheritance works. |
| `yield`, `yield from` | rejects | `portable` accepts; build fails: `vec_int_get` undeclared |
| `sum(x * x for x in range(5))` | rejects | generation refuses: `sum()` takes a list variable |

Two `backend_capabilities.json` entries claim `run: matches` while the C backend
fails on the same features:

- `context_managers`: the probe never calls a method on the handle.
- `f_strings`: the probe never uses a format spec.

The matrix measures one form per feature, so it cannot satisfy criterion 3.

## Open C items

From `TODO.md` and the test tables. Each must be fixed or refused.

- ~~f-string `%` spec gives wrong output.~~ Fixed: every spec now follows `format()` (`c17_fstring_format_specs`).
- ~~File handle methods in `with open`.~~ Fixed: `write`, `read`, `readline`; the file closes on `return` and on exceptions (`c18_with_open_file_methods`).
- ~~`set[str]` maps to `set_int`.~~ Fixed (`c20_set_of_str`). Also fixed: `set.remove()` of a missing element did not raise
  (`c19_set_remove_missing`); `list[str]` elements were STC `cstr` used as ints (`c21_list_of_str_elements`).
- ~~Set iteration order.~~ Order-dependent set loops are refused (`c27_set_loop_order_dependent`).
- ~~Comprehensions over a `str` or a `str.split()` result.~~ Fixed (`c254`, `c259`).
- `str` code points (`len`, index, slice, `find`), `split`, the `strip` family, `find`/`replace` arguments: fixed (`c22_str_code_points`).
- `upper()`/`lower()`: fixed with tables generated from CPython (`c23_str_case_mapping`).
- ~~`print()` of containers printed an address.~~ Lists and dicts print their repr (`c161`, `c162`);
  so do `str()` and f-strings of them (`c166`). Sets stay refused, as their order is not reproduced (`c163`).
- ~~Missing string methods, `float(str)`, `str * int`, `list * int`.~~ Fixed (`c394` to `c396`, `c147`).
- ~~Module-level containers and `global`.~~ Fixed (`c381`-`c386`); a value that needs a later name is refused (`c387`, `c389`).
- ~~Module-level statements and the guard's body.~~ Fixed (`c73`, `c388`, `c390`, `c398`-`c400`, `c405`; refused: `c406`).
- ~~`try` in an `__init__`.~~ Fixed (`c401`, `c408`).
- ~~`Enum`.~~ Fixed (`c403`, `c404`), as are `IntEnum`, `StrEnum`, `(int, Enum)` and `(str, Enum)` (`c407`, `c412`, `c413`,
  `c417`, `c418`; refused: `c414`, `c419`). `Flag` is refused.
- ~~`sys.exit` inside a function.~~ Fixed (`c409`-`c411`; refused: `c416`).
- ~~`try/finally`.~~ Fixed (`c391`-`c393`).
- ~~Inheritance and `super()`.~~ Fixed for one base class (`c330`-`c348`, `c358`); other forms are refused (`c349`-`c357`). An instance's
  destroy function identifies its class, so overriding and `isinstance` need no new field.
- ~~`sum()` over an expression, not just a variable.~~ Fixed; `sorted`, `sum`, `min` and `max` also take a dict, set or `str` (`c262`).
- ~~Dict iteration: H7 (`str` keys), H12 (insertion order), `for k in d`.~~ Fixed (`c24_dict_insertion_order`).
  Also fixed: `d[k] = v` kept the old value of an int key; adding a key during iteration now raises
  `RuntimeError` (`c25_dict_changed_during_iteration`).
- ~~Containers of `bool` print `1`/`0`.~~ Fixed (`c216`): lists, dicts and sets hold `bool`. A bool stored in a container of `int` is refused (`c53`).
- ~~Dicts of `str` and of lists.~~ Fixed (`c217`-`c219`): a dict owns its `str` values, and `d[k]` of a dict of lists is the stored list.
- ~~A callee that grows a row, or a later change to a row a `for` target still names, printed the old row.~~ Refused (`c220`, `c221`).
- List methods, `sort(reverse=...)`, `==` on lists of `int`, `float` or `str`, dict `pop`, `setdefault`, `update`,
  `clear`, and `del c[k]` are translated (`c205`, `c206`). `sort(key=...)`, `list(x)`, `set(x)` and `dict(d)` too
  (`c267`, `c269`), and `min` and `max` with `key=` (`c276`). `T | None` holds for class instances (`c278`, `c279`), scalars and
  containers (`c283`, `c288` to `c293`),
  and calls take default values and keyword arguments (`c280`). A dataclass field may hold an instance (`c284`),
  and a sort key may be a tuple (`c285`). Tuples are values, dict keys and set elements, and `enumerate` and `zip`
  work (`c298` to `c306`). `copy`, `reversed`, set operators and
  `min` and `max` of strings do too (`c322` to `c327`). `dict.popitem`, `del xs[i:j]`,
  `|` of dicts and `default=` do as well (`c660` to `c666`).
- `except X as e` gives `str(e)` (`c207`). A text that varies between CPython versions, such as that of `1 // 0`, stops the
  program when it is read (`c212`).
- Type gaps: unannotated retyping keeps the first type.
  ~~`f([1, 2])` to `list[float]`~~ refused (`c116`).
  ~~An expression of unknown type is typed `int`.~~ Refused; a call to a function defined later is typed
  by its annotation (`c155`-`c157`, `c160`). A bare `list`, `dict` or `set` annotation holds `int` unless
  a literal gives its type (`c158`, `c159`).
- Reassigning a list parameter emits `a = {0};`.
- ~~Names that collide with libc or runtime functions.~~ Renamed when bound (`c58_library_names`).
- ~~Bare `raise` after a nested `try` re-raises the nested exception.~~ Fixed (`c57`).
- ~~`**=` is not translated.~~ Fixed.
- ~~`math` functions are raw C calls.~~ Fixed: 38 functions and 5 constants; other names are refused (`c50`-`c52`).
- ~~String temporaries leak.~~ Fixed (`c198`, `c201`).
- ~~`sum` of an empty `list[float]` prints `0.0`.~~ Stops instead (`c55`); non-empty sums now match (`c54`).
- ~~`set[float]` may hold both `0.0` and `-0.0`.~~ Fixed for sets and dict keys (`c28_float_zero_keys`).
- ~~`str(float)` and f-string floats use the native C format.~~ Already Python repr (`c56_float_repr`).
- `KNOWN_FAILURES`: `containers.py` (non-range `for` iterable),
  `comprehension_filters.py` (non-range dict comprehension).
- ~~The 20 `REFUSED` probes: final answer or gap?~~ Decided below (2026-12-18).
  `multigen check --profile c` runs the converter and reports its first refusal with a line
  (`test_c_probe_is_reported_by_check`).

## Refused probes

Final refusals satisfy criterion 1. Gaps stay refused until fixed and count under criteria 3 and 5.

| Decision | Probe | Reason |
|-|-|-|
| Final | `c07` `with` on a non-`open` object | Custom context managers are out of scope |
| Final | `c09` `min(1, 2.5)` | The result's type depends on its value |
| Final | `c13` field assigned two types | Dynamic typing |
| Final | `h02` variable re-annotated with another type | Dynamic typing |
| Final | `c27` set loop that depends on order | Contract: `semantic-contracts.md` |
| Final | `c41` int literal beyond 64 bits | Contract: `semantic-contracts.md` |
| Final | `s06` binding `int`, `float`, `bool` | Would change what the type names mean |
| ~~Final~~ Fixed | `c14` unannotated set literal | `c268` |
| ~~Gap~~ Fixed | `c04` `for`/`while` with `else` | `c61` |
| ~~Gap~~ Fixed | `c05` `except (A, B)` | `c63`; permitted by the `c` profile only |
| ~~Gap~~ Fixed | `c06` `try`/`else` | `c63`, `c64`; permitted by the `c` profile only |
| ~~Gap~~ Fixed | `c12` `return` in `__init__` | `c62` |
| ~~Gap~~ Fixed | `p5`, `h06` slice steps | `c67` |
| Final | `s08` `divmod()` | Returns a tuple. `chr()` is fixed (`c65`, `c66`) |
| ~~Gap~~ Fixed | `m03` `dict[str, float]` | `c59` |
| ~~Gap~~ Fixed | `h01` container first bound inside a block | `c100` |
| ~~Gap~~ Fixed | `h11` method grows a list parameter | `c101`, `c102` |
| ~~Final~~ Fixed | `c103` mutated parameter also bound by a comprehension | Lists are held by pointer |
| Final | `c53` bool in a container of `int` | Contract: `semantic-contracts.md`; declare the container as holding `bool` |
| ~~Final~~ Fixed | `c73` module-level statement other than a constant | It runs when `main` starts |
| ~~Gap~~ Fixed | `c74` set operators | `c322`, `c326` |
| Final | `c75` `and`/`or` over operands of different types | The result's type depends on its value |
| ~~Gap~~ Fixed | `c93` method call on a list element | `c104` |
| ~~Final~~ Fixed | `c107`-`c111` a change through one of two names for a list | Lists are held by pointer and counted; see `c-allocation.md` |
| ~~Final~~ Fixed | `c244`, `c245` a change through one of two names for a set or int-keyed dict | As `c107`-`c111` |
| ~~Final~~ Fixed | `c109`, `c112`, `c113` a change through one of two names for an instance | Instances are shared by pointer (`c167`) |
| ~~Gap~~ Fixed | `c114` list or dict of class instances | `c189`, `c190` |
| ~~Final~~ Fixed | `c191`-`c193` a list field resized through another name for its instance | As `c107`-`c111` |
| ~~Gap~~ Fixed | `c194` container of NamedTuples | A NamedTuple is an instance, as a tuple is |
| Gap | `c196` set of instances | `TODO.md` |
| Final | `c195` print() of a list of instances | Python prints addresses |
| ~~Final~~ Fixed | `c172`, `c176` a list field changed through one of two names | As `c107`-`c111` |
| ~~Final~~ Fixed | `c173` container field of a NamedTuple | The copies point to one container |
| ~~Final~~ Fixed | `c174`, `c175` one list passed as two arguments to a callee that changes it | As `c107`-`c111` |
| ~~Final~~ Fixed | `c178`, `c179` `t[k] op= v` whose key calls a function, or whose right side calls one when the target goes through a field or row | The container and key are evaluated once, first |
| ~~Final~~ Fixed | `c181` loop over a returned list field that the body resizes | As `c107`-`c111` |
| Final | `c187`, `c188` generator expression outside `sum`, `min`, `max`, `sorted`, `any`, `all` | C builds a list; use a list comprehension |
| ~~Final~~ Fixed | `c115` list parameter both mutated and rebound | As `c107`-`c111` |
| Final | `c116`-`c132`, `c136`-`c143` a value of another type than the declared one | Contract: `semantic-contracts.md` |
| Final | `c258` `any()` or `all()` over a set, with a condition that may raise | Contract: `semantic-contracts.md` |
| Final | `c263` a comprehension over a set whose elements may raise, in a module with a `try` | The handler shows which element came first |
| Final | `c264` `sorted`, `sum`, `min` or `max` of floats from a set | A float sum, a `nan` and the sign of a zero depend on the order |
| Final | `c271` `sorted(s, key=...)` of a set | Elements with equal keys keep the set's order |
| Final | `c286` a tuple sort key with effects | C computes the first elements of all keys, then the second |
| Final | `c281` keyword arguments with effects, out of parameter order | C passes them in parameter order |
| Final | `c282`, `c287` a list, dict, set or instance as a default value | Every call would share it |
| Final | `c294` an operand that may be None before one with effects | C checks for None first; testing `is not None` lifts this |
| Final | `c295` `is` between two values that may be None | It depends on CPython's cache of small ints |
| Final | `c296` a union of two types other than None | A C variable has one type |
| Final | `c277` `max(s, key=...)` of a set | Of elements with equal keys, the set's order picks one |
| Final | `c272` a sort key that changes an object | CPython raises `ValueError` if it changes the list |
| Gap | `c156` dict comprehension with float keys | `TODO.md` |
| ~~Gap~~ Fixed | `c150`, `c157` index of a literal or a call's result | `c316`, `c317` |
| Final | `c328`, `c329` `reversed()` that is kept, or zipped while the loop changes its list | Python reads the list as it changes; use `list(reversed(xs))` |
| Final | `c319`, `c320` a dict view kept or compared | It follows its dict; use `list(d.keys())` |
| Gap | `c159` non-int element under a bare `list`, `dict` or `set` annotation | `TODO.md` |
| Final | `c208` `del` of a name | A C variable cannot be removed |
| Final | `c209` a caught exception used other than as text | C keeps its type and text only |
| ~~Gap~~ Fixed | `c149` `==` of two lists of `int`, `float` or `str` | `c205` |
| Gap | `c210` `==` of other containers | |
| ~~Final~~ Fixed | `c220`-`c222` a change to a list in a list or dict through one of two names | As `c107`-`c111` |
| Gap | `c223` dict of dicts or of sets | `TODO.md` |
| Final | `c225` search of a list for a value of another type | Contract: `semantic-contracts.md` |
| ~~Final~~ Fixed | `c211`, `c233`-`c236` a list read before an operand that may replace it | The statement holds it |
| Final | `c237`, `c238` `s.xs += f(s)`, or a dict or set field, where `f` may replace the field | Bind the right side to a variable |
| Final | `c94`, `c95` `TypeVar` | Refused for every backend; use concrete types |
| Final | `c96`-`c99` forms the row notes exclude | Two `for` clauses, `with` without `as` or with two managers, `!r` |
