# TODO

## Medium

- [ ] **f-string format specs are wrong on every backend but C.** C++ and Go print wrong values (`{2**40:d}` is `0` in C++, `%` shifts later arguments); OCaml, Haskell and Rust fail to build; LLVM refuses f-strings. The shared `format_spec_to_printf` pastes the Python spec into printf. Fixed in C by parsing the spec at conversion time.

- [ ] **Float gaps left after int promotion.** Each backend now passes `floats.py`; these forms do not:
  - `str(float)` and f-string floats use the native format in C++.
  - Class methods get no promotion in Rust, Go or Haskell.
  - Go folds the literal `-0.0` to `0.0`.
  - The LLVM JIT does not link the C runtime, so a JIT-run program that prints a float fails on `multigen_print_float`.

- [ ] **LLVM negative list indices raise IndexError.** The runtime takes `size_t` indices, so `xs[i]` with `i = -1` is out of range instead of the last element. C, C++, Rust and Go count from the end.

- [ ] **`try/else`, `finally`, `except ... as e`, and other exception names are refused.** No backend translated them correctly: `else` ran under the handlers, `finally` was skipped on an unmatched exception or a return. C now translates `else` and `except (A, B)`, and only the `c` profile permits them (`permitted_forms`). `finally` and `as e` remain refused everywhere.

- [ ] **Integer overflow contract: only C conforms.** The contract (`docs/dev/semantic-contracts.md`): `int` is 64-bit, and a result beyond it stops the program with exit status 1, uncatchable. C++ raises only in `**` and wraps elsewhere (undefined behaviour); Rust panics or wraps by build profile; Go, Haskell, OCaml and LLVM wrap.

- [ ] **Declared-type contract: only C conforms.** The contract (`docs/dev/semantic-contracts.md`): a value whose type differs from the declared type, such as an int where `float` is declared, is refused. The other backends do not refuse it; Go and LLVM also do not convert an int argument to a float parameter.

- [ ] **C int arithmetic checks cost up to 17% in tight loops.** A multiply-accumulate loop (`t = (t * 31 + i) % 1000003`, 10^8 iterations) takes 0.47 s against 0.40 s unchecked. Range analysis could drop checks whose operands are provably small.

- [ ] **`break` and `continue` pass validation, but only C translates them.** C++, Rust, Go and OCaml refuse them during generation. A for target read after its loop has the same gap: C keeps its last value (`c45`), the other backends are unaudited.

- [ ] **`**=` is not translated.** Only the binary `**` has integer helpers.

- [ ] **LLVM uses the return value of `main` as the exit status**, so `main() -> int` returning non-zero fails where CPython exits 0.

- [ ] **Function names that are target keywords are not escaped.** A Python function named `mod` does not compile in Rust (`expected identifier, found keyword`).

- [ ] **The bounds prover leaves nested and attribute subscripts UNKNOWN.** Element lengths are not tracked, so `m[i][j]` and `self.items[i]` are never proved, and strict mode rejects them. Loop invariants are limited to counters changed only by `+=`/`-=` a constant.

- [ ] **Reassigning a container parameter does not compile in Rust.** Rust assigns `vec![...]` to a `&mut Vec` parameter. C translates a rebound parameter and refuses one both mutated and rebound (`c115`).

- [ ] **OCaml container parameters do not compile**: dicts are emitted as `[]` and indexed with `d.(k) <- v`, and `append` rebinds a local. Haskell refuses mutated array parameters outright.

- [ ] **Haskell `main` cannot append to a list or print a dict value.** `xs.append(4)` emits `xs = xs ++ [4]` inside a `do` block (parse error); `print(d["a"])` on a `dict[str, int]` is an ambiguous `printValue` type.

- [ ] **Haskell functions other than `main` cannot print.** `print` outside `main` is now refused; a `None`-returning function would need an `IO ()` type and a `do` block.

- [ ] **Rust set comprehensions over `range(a, b)` do not compile**: the map closure is `|x| x` over `&i32`, producing `HashSet<&i32>`. One-argument `range` emits `|&x| x` and works.

- [ ] **LLVM `print(len(xs))` fails**: "Print for type IRDataType.VOID not implemented".

- [ ] **Dict iteration order is unaudited in Haskell and OCaml.** Haskell's `Data.Map` iterates in key order, not insertion order. LLVM, C++, Rust and Go record insertion order.

- [ ] **C never frees class instances.** They are heap objects shared by pointer (`c167`); freeing needs the ownership scheme that criterion 6 needs for strings and containers.
- [ ] **`multigen check` omits a constraint diagnostic's remediation.** A two-`for` comprehension reports only "Validation failed for Comprehensions"; the constraint that names the cause ("One `for` clause per comprehension") is in `remediation` and never printed (`c96`).

- [ ] **`.items()` unpacking is narrower on some backends.** C and LLVM accept only `dict[int, int]` in comprehensions (and no string-keyed maps anywhere); Go and C reject a loop name already bound outside the loop; Rust rejects mutating the dict inside its own loop. Each refuses rather than miscompiles.

- [ ] **The validator still admits shapes some converters cannot build**: C++ comprehensions inside class methods emit `[](x)` lambdas; Rust's non-`.items()` tuple-target comprehension path emits unbound names (unreachable through the validator).

- [ ] **`Enum` members are silently discarded by six backends** at the emitter level (C, C++, Go, Haskell, OCaml, Rust, TypeScript emit an empty type). The validator blocks enums upstream, so this is reachable only through direct emitter use.

- [ ] **Haskell refuses `try`/`except` and `with`.** `catch` and `bracket` run in IO, and the forms the converter emitted did not build in pure functions or in `main`. Supporting them needs variables assigned in the body to stay visible after it, and a typed `fromException` per handler.

- [ ] **TypeScript represents Python `int` as `number`**, losing precision above `2**53`, and its builder passes `--no-check`, so generated type errors are never caught.

- [ ] **C builds fail for `Callable` parameters.** `def use(f: Callable[[int], str], n: int)` emits an invalid declaration instead of a refusal (criterion 1).

- [ ] **C runs plain call arguments in unspecified order.** `f(g(c), h(c))` with side effects on `c` may run `h` first under gcc. f-string fields, concatenation and comparison operands are already bound in order (`c198`).

## C: refused forms (feature requests)

Each form below is refused with a diagnostic, so none gives a wrong answer. They do not block exit criterion 5 (`docs/dev/c-exit-criteria.md`).

- [ ] **C `str.split()` results cannot be iterated by comprehensions or a `for` over the call.** `split` returns `multigen_string_array_t*`, while `list[str]` is `vec_cstr`; comprehensions over the former are refused.

- [ ] **C refuses containers of `bool`.** Containers store a bool as an int, so a read printed `1`. Support needs `vec_bool`, `set_bool` and `map_*_bool` types, or a bool flag per element. Many converter paths name `vec_int` and `str_int_map` directly.

- [ ] **C dict methods other than `keys`/`values`/`items` and `get(k, default)` are refused.** `get(k)` without a default (`c165`), `pop`, `setdefault`, `update` and `del d[k]` have no translation; comprehensions over a dict (`[k for k in d]`) are refused too.

- [ ] **C refuses `--prefer container_mode=generated`.** Its templates fell behind the converter: list, dict and set programs failed to build. Support needs the templates brought level with the runtime containers, and tests that build in this mode.

- [ ] **C refuses common methods and forms.** Each is refused with a diagnostic, so no answer is wrong, but ordinary programs stop at them: `list.insert`, `pop(i)`, `remove`, `index`, `count`, `sort`, `reverse`, `clear`, `extend`; `pop`, `del`; `str.index`, `title`, `center`, `isdigit` and other predicates; `float(str)`; `super()` and inheritance; iterating a file; `t[k] /= v` (the shared validator cannot type a subscript target); `any()` and `all()` of a generator expression; `min`/`max` of a `list[str]`; a `for` loop over a generator function's call; comprehensions over nested lists, whose loop variable would copy a row's header; reading `dict[int, str]`; `in`, `index`, `count` and `remove` on a list of instances, which need `==`; sets of instances and containers of NamedTuples (`c194`, `c196`).

- [ ] **C refuses changes to a list, dict or set through a second name** (`c107`-`c111`). Holding containers by pointer, as class instances now are, would translate them; it changes every container path. Option C in `docs/dev/c-instances-and-container-fields.md`.

- [ ] **C refuses `str * int`, comparisons of two lists, indexing a literal or a call's result, and dict comprehensions with float keys** (`c147`, `c149`, `c150`, `c156`, `c157`). Each failed to build before it was refused.

- [ ] **C reads a bare `list`, `dict` or `set` annotation as holding `int`** unless a literal value gives the type (`c158`). A non-int element is refused with a hint to name the element type (`c159`). Inferring the element type from appends, arguments and returns would accept more programs.

- [ ] **C refuses set operators, `list * int`, `list.copy()` and `list()`.** They were emitted as C arithmetic on structs or as unknown calls, so they never built. Set operators and `list * int` are now refused (`c74`).

- [ ] **C module constants are scalars only.** `int`, `float`, `bool` and `str` constants are folded and declared; a module-level list, dict or call result is refused. Containers need an initializer that runs before `main`.

## Low

- [ ] **C strings bound to names still leak.** Temporaries that one expression allocates and reads are freed (`c198`). Not yet freed: str locals, `s += t`, list literals and comprehensions of `str` (`cstr_from` copies never dropped), f-string fields with a spec (`multigen_pyformat_str`), slices of a temporary, `read()`/`readline()` results, and str arguments to user functions. Next steps for criterion 6: str locals that do not escape, then local containers, then instances.

- [ ] **Direct compilation discards compiler stderr.** The pipeline reports only `Direct compilation failed`; diagnosing it means rerunning the toolchain by hand.

- [ ] **`scripts/test_llvm_memory.sh` cannot detect the failures it looks for.** AddressSanitizer output goes to `*_asan.log` via `log_path` but the script greps `*_output.txt`. Its `((passed++))` also returns 1 under `set -e`, aborting on the first successful benchmark.

- [ ] **`make test-benchmark` invokes `tests/benchmarks.py`, which does not exist.**

- [ ] **`ASTAnalyzer` reports Enum members as undeclared globals** (`Global variable 'IDLE' used without type annotation declaration`).

- [ ] **`BoundsChecker.analyze` finds nothing when given a Module node** -- it reports "Analyzed 0 memory regions" and misses even `a[5]` on a 3-element list. It works when handed a `FunctionDef`, which is what the pipeline passes.

- [ ] **Reusing one `LLVMEmitter` for a second module** raises `DuplicatedNameError`; the module is never reset between calls.

- [ ] **The validator rejects plain classes that the C backend translates correctly.** `class Point:` with an `__init__` fails on the missing `self` annotation and `__init__` return type, while C emits a working `typedef struct Point` and `Point_new`. Needs a decision on the method contract before it can be fixed.
