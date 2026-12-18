# C backend: exit criteria

C is the first backend in the serial hardening plan. Other backends are frozen:
no new features, but their tests keep running and regressions are fixed.
A frozen backend's `KNOWN_FAILURES` entries may not grow.

C is done when every criterion below holds.

## Prerequisites: semantic contracts

These decisions apply to every backend. Settle them before C work fixes their behaviour.

- **Integer overflow.** Python ints are unbounded. C wraps (undefined behaviour) except in `**`.
  Proposal: `int` is 64-bit and overflow traps. Also settles `int(str)` above 64 bits.
- **Dict and set iteration order.** Insertion order, refused iteration, or documented hash order.
  Blocks H7 and H12. C set iteration already prints a different order from CPython, silently.
- **`break` and `continue`.** They pass validation, but no backend translates them.
- **Operations that raise.** `static_profile.py` records `10 // 0` inside `try` dying of SIGFPE.
  `differential_errors/zero_division_*.py` now pass, so check whether this note is stale.

## Criteria

1. **No wrong answers.** If the `c` profile accepts a program, the program builds.
   Its stdout and exit status then match CPython's.
   Anything else must be refused, with a diagnostic, before code is generated.
2. **The C profile is the default for `--target c`.** Today `convert` and `build` use `portable`.
   `portable` accepts generators, which the `c` profile rejects (`STATIC.BACKEND_UNSUPPORTED`).
   They reach `gcc` and fail there.
3. **Every accepted sub-form has a differential fixture.** This means each row the `c` profile
   accepts in `docs/supported_syntax.md`, and each form named in that row's notes.
   One capability probe per feature is not enough: see the evidence below.
4. **Zero known failures.** No `"c"` entries in `KNOWN_FAILURES` in `tests/test_compilation.py`.
   `tests/test_c_differential_probes.py` has an empty `KNOWN_FAILURES`.
5. **Every C item in `TODO.md` is closed,** either fixed or turned into a validation refusal.
6. **The sanitizers run clean.** ASan and UBSan over the C differential corpus report nothing.
   This covers the `cstr_from` leaks and signed overflow. No C sanitizer target exists yet.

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
| `class Dog(Animal)` with `super().__init__` | accepts | generation refuses: `super()` |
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
- Set iteration order (see prerequisites).
- Comprehensions over a `str.split()` result (`multigen_string_array_t*`) are refused.
- `str.startswith` and the other missing string methods: list the gaps against
  the methods `supported_syntax.md` names.
- Inheritance and `super()`: the validator accepts them, so either support or refuse them.
- `sum()` over an expression (a call or a comprehension), not just a variable.
- Dict iteration: H7 (`str` keys), H12 (insertion order), `for k in d`.
- Type gaps: a call to a function not yet converted is typed `int`; `f([1, 2])` to `list[float]`;
  unannotated retyping keeps the first type.
- Reassigning a list parameter emits `a = {0};`.
- Names that collide with libc or runtime functions (`printf`, `strlen`, `print`).
- Bare `raise` after a nested `try` re-raises the nested exception.
- `**=` is not translated.
- String temporaries leak (`cstr_from`, f-string results, `multigen_pyformat_str`).
- `sum` of an empty `list[float]` prints `0.0`; Python prints `0`.
- `set[float]` may hold both `0.0` and `-0.0`.
- `str(float)` and f-string floats use the native C format.
- `KNOWN_FAILURES`: `containers.py` (non-range `for` iterable),
  `comprehension_filters.py` (non-range dict comprehension).
- The 17 `REFUSED` probes in `test_c_differential_probes.py`: decide, for each, whether
  refusal is the final answer or a gap. Move refusals from generation into the `c` profile
  so `multigen check` reports them (criterion 1).
