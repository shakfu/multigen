# TODO

## Medium

- [ ] **f-string format specs are wrong on every backend but C.** C++ and Go print wrong values (`{2**40:d}` is `0` in C++, `%` shifts later arguments); OCaml, Haskell and Rust fail to build; LLVM refuses f-strings. The shared `format_spec_to_printf` pastes the Python spec into printf. Fixed in C by parsing the spec at conversion time.

- [ ] **Float gaps left after int promotion.** Each backend now passes `floats.py`; these forms do not:
  - An int argument to a float parameter is not promoted in Go or LLVM.
  - `str(float)` and f-string floats use the native format in C and C++.
  - Class methods get no promotion in Rust, Go or Haskell.
  - Go folds the literal `-0.0` to `0.0`.
  - The LLVM JIT does not link the C runtime, so a JIT-run program that prints a float fails on `multigen_print_float`.

- [ ] **LLVM negative list indices raise IndexError.** The runtime takes `size_t` indices, so `xs[i]` with `i = -1` is out of range instead of the last element. C, C++, Rust and Go count from the end.

- [ ] **`try/else`, `finally`, `except ... as e`, and other exception names are refused.** No backend translated them correctly: `else` ran under the handlers, `finally` was skipped on an unmatched exception or a return. C's handler state supports `else` and `finally` once each backend does.

- [ ] **Integer overflow is not uniform.** Python ints are unbounded. C, C++ and Rust raise only in `**`; other arithmetic wraps in C and C++ (undefined behaviour), panics or wraps in Rust by build profile, and wraps in Go, Haskell, OCaml and LLVM. Decide a contract, such as `int` is 64-bit and overflow traps.

- [ ] **`break` and `continue` pass validation but no backend translates them.** C, C++, Rust, Go and OCaml refuse them during generation.

- [ ] **A bare `raise` after a nested `try` in the same C handler re-raises the nested exception**: the runtime holds one current exception.

- [ ] **`**=` is not translated.** Only the binary `**` has integer helpers.

- [ ] **LLVM uses the return value of `main` as the exit status**, so `main() -> int` returning non-zero fails where CPython exits 0.

- [ ] **Function names that are target keywords are not escaped.** A Python function named `mod` does not compile in Rust (`expected identifier, found keyword`).

- [ ] **The bounds prover leaves nested and attribute subscripts UNKNOWN.** Element lengths are not tracked, so `m[i][j]` and `self.items[i]` are never proved, and strict mode rejects them. Loop invariants are limited to counters changed only by `+=`/`-=` a constant.

- [ ] **Reassigning a container parameter does not compile in C or Rust.** C emits `a = {0};` for `a = [0, 0, 0]` (any list-literal reassignment); Rust assigns `vec![...]` to a `&mut Vec` parameter.

- [ ] **OCaml container parameters do not compile**: dicts are emitted as `[]` and indexed with `d.(k) <- v`, and `append` rebinds a local. Haskell refuses mutated array parameters outright.

- [ ] **Haskell `main` cannot append to a list or print a dict value.** `xs.append(4)` emits `xs = xs ++ [4]` inside a `do` block (parse error); `print(d["a"])` on a `dict[str, int]` is an ambiguous `printValue` type.

- [ ] **Haskell functions other than `main` cannot print.** `print` outside `main` is now refused; a `None`-returning function would need an `IO ()` type and a `do` block.

- [ ] **Rust set comprehensions over `range(a, b)` do not compile**: the map closure is `|x| x` over `&i32`, producing `HashSet<&i32>`. One-argument `range` emits `|&x| x` and works.

- [ ] **LLVM `print(len(xs))` fails**: "Print for type IRDataType.VOID not implemented".

- [ ] **Dict iteration order is unaudited in Haskell and OCaml.** Haskell's `Data.Map` iterates in key order, not insertion order. LLVM, C++, Rust and Go record insertion order.

- [ ] **C set iteration order differs from CPython, silently.** `for x in s` over `{40, 3, 17, 1000, 2, 9}` prints `40 1000 2 17 9 3`; CPython prints `17 2 3 40 1000 9`. CPython's order for `int` follows its hash table layout; for `str` it changes per process. Decide with dict order: refuse set iteration whose result depends on order, or document it.

- [ ] **C `str.split()` results cannot be iterated by comprehensions.** `split` returns `multigen_string_array_t*`, while `list[str]` is `vec_cstr`; comprehensions over the former are refused.

- [ ] **C dict iteration is wrong or missing (REVIEW_C.md H7, H12).** Decision needed first: insertion-ordered maps, refuse iteration, or document hash order.
  - H12: `.keys()` on an int-keyed dict yields hash order. Inserting `50 3 17 1000 2` iterates as `1000 50 2 17 3`.
  - H7: a `str`-keyed dict cannot be iterated; the runtime map has no iterator.
  - `for k in d` without `.keys()` does not compile.
  - Probes `h07_dict_str_keys_iteration` and `h12_dict_iteration_order` are strict xfails.

- [ ] **C type gaps.**
  - A call to a function not yet converted is typed `int`.
  - `f([1, 2])` to a `list[float]` parameter does not compile.
  - Unannotated retyping (`t = 1; t = 2.5`) keeps the first type.
  - `int(str)` raises ValueError above 64 bits, where Python succeeds. Tied to the overflow contract above.

- [ ] **C names that collide with libc or runtime functions are not escaped** (`printf`, `strlen`, the runtime's `print` macro). C keywords are.

- [ ] **`.items()` unpacking is narrower on some backends.** C and LLVM accept only `dict[int, int]` in comprehensions (and no string-keyed maps anywhere); Go and C reject a loop name already bound outside the loop; Rust rejects mutating the dict inside its own loop. Each refuses rather than miscompiles.

- [ ] **The validator still admits shapes some converters cannot build**: C++ comprehensions inside class methods emit `[](x)` lambdas; Rust's non-`.items()` tuple-target comprehension path emits unbound names (unreachable through the validator).

- [ ] **`Enum` members are silently discarded by six backends** at the emitter level (C, C++, Go, Haskell, OCaml, Rust, TypeScript emit an empty type). The validator blocks enums upstream, so this is reachable only through direct emitter use.

- [ ] **Haskell refuses `try`/`except` and `with`.** `catch` and `bracket` run in IO, and the forms the converter emitted did not build in pure functions or in `main`. Supporting them needs variables assigned in the body to stay visible after it, and a typed `fromException` per handler.

- [ ] **TypeScript represents Python `int` as `number`**, losing precision above `2**53`, and its builder passes `--no-check`, so generated type errors are never caught.

## Low

- [ ] **C string temporaries leak.** List literals and comprehensions of `str` copy each element with `cstr_from` and never drop it. Each f-string result (`multigen_sprintf_string`), each `str` field formatted with a spec (`multigen_pyformat_str`), and each `read()`/`readline()` result is heap memory that is never freed.

- [ ] **C `sum` of an empty `list[float]` prints `0.0`**; Python prints `0`.

- [ ] **A C `set[float]` may hold both `0.0` and `-0.0`**; Python treats them as one key.

- [ ] **Direct compilation discards compiler stderr.** The pipeline reports only `Direct compilation failed`; diagnosing it means rerunning the toolchain by hand.

- [ ] **`scripts/test_llvm_memory.sh` cannot detect the failures it looks for.** AddressSanitizer output goes to `*_asan.log` via `log_path` but the script greps `*_output.txt`. Its `((passed++))` also returns 1 under `set -e`, aborting on the first successful benchmark.

- [ ] **`make test-benchmark` invokes `tests/benchmarks.py`, which does not exist.**

- [ ] **`ASTAnalyzer` reports Enum members as undeclared globals** (`Global variable 'IDLE' used without type annotation declaration`).

- [ ] **`BoundsChecker.analyze` finds nothing when given a Module node** -- it reports "Analyzed 0 memory regions" and misses even `a[5]` on a 3-element list. It works when handed a `FunctionDef`, which is what the pipeline passes.

- [ ] **Reusing one `LLVMEmitter` for a second module** raises `DuplicatedNameError`; the module is never reset between calls.

- [ ] **The validator rejects plain classes that the C backend translates correctly.** `class Point:` with an `__init__` fails on the missing `self` annotation and `__init__` return type, while C emits a working `typedef struct Point` and `Point_new`. Needs a decision on the method contract before it can be fixed.
