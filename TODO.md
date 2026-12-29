# TODO

## Next: finish the C work in progress

NUL characters, `RecursionError` and local modules are implemented and uncommitted, as are the five gaps before them (type aliases, `heapq`, `os.remove`, `sorted(d.items())`, an int in a float place). The full suite with `MULTIGEN_SANITIZE=1` gave 3,922 passed and 1 failed.

- [ ] **Fix the stale test `test_module_statements_are_refused[R: float = 2...]`** (`tests/test_c_module_level.py:37`). Its program never uses `R`, so the constant is now converted. A program that prints `R` is still refused: make the test print it.

- [ ] **Local modules: a quoted name inside an alias is not renamed.** With a name clash, `Table = dict[str, "Path"]` in an imported file keeps `Path`, and the program is refused. `visit_Assign` in `frontend/local_modules.py` must treat such a value as an annotation, and so must `X: TypeAlias = "..."`.

- [ ] **Local modules: a name that only another file defines gives a C compiler error.** `a.py` calls `main()` without defining it, which is a `NameError` in Python. Refuse it with the file and line.

- [ ] **Run the checks not yet run on this work**: GCC 16, Python 3.14, the reversed argument order (`MULTIGEN_RIGHT_TO_LEFT=1`) for fixtures `c717` to `c737`, `make demo`, and Linux. Then run the full suite again.

- [ ] **Test the C backend on 20 programs that we did not write.** Count how many compile unchanged and match CPython; 15 would make it useful. Rules, fixed before any result:
  - Public repositories with a permissive licence, pinned to a commit. No compiler tests or benchmarks.
  - Command-line programs of 50 to 1,000 lines with annotated functions, which import only the standard library and their own files.
  - At most two from one repository, and at most five pure algorithms.
  - Taken in the order the search gives them. List each skipped one with the rule it failed, and count those skipped for an installed package.
  - Inputs are written before the program is compiled. Read each program before running it, and leave out any that use the network or change files outside their directory.
  - Record every blocker of a failure, not only the first, and rank the missing features by how many programs each blocks.

- [ ] **Decide on the direction of the C backend, after that test**: a separate `cgen` project, and whether it should also build extension modules for CPython. The backend imports about 30 lines from the rest of multigen; the shared validator, the tests and the CLI are the work.

## Medium

- [ ] **f-string format specs are wrong on every backend but C.** C++ and Go print wrong values (`{2**40:d}` is `0` in C++, `%` shifts later arguments); OCaml, Haskell and Rust fail to build; LLVM refuses f-strings. The shared `format_spec_to_printf` pastes the Python spec into printf. A computed width, as in `f"{n:>{w}}"`, is dropped without a diagnostic. Fixed in C by parsing the spec at conversion time.

- [ ] **Float gaps left after int promotion.** Each backend now passes `floats.py`; these forms do not:
  - `str(float)` and f-string floats use the native format in C++.
  - Class methods get no promotion in Rust, Go or Haskell.
  - Go folds the literal `-0.0` to `0.0`.
  - The LLVM JIT does not link the C runtime, so a JIT-run program that prints a float fails on `multigen_print_float`.

- [ ] **LLVM negative list indices raise IndexError.** The runtime takes `size_t` indices, so `xs[i]` with `i = -1` is out of range instead of the last element. C, C++, Rust and Go count from the end.

- [ ] **`try/else`, `finally`, `except ... as e`, and other exception names are refused.** No backend translated them correctly: `else` ran under the handlers, `finally` was skipped on an unmatched exception or a return. C now translates `else`, `finally`, `except (A, B)` and `as e`, and only the `c` profile permits them (`permitted_forms`).

- [ ] **Integer overflow contract: only C conforms.** The contract (`docs/dev/semantic-contracts.md`): `int` is 64-bit, and a result beyond it stops the program with exit status 1, uncatchable. C++ raises only in `**` and wraps elsewhere (undefined behaviour); Rust panics or wraps by build profile; Go, Haskell, OCaml and LLVM wrap.

- [ ] **Declared-type contract: only C conforms.** The contract (`docs/dev/semantic-contracts.md`): a value whose type differs from the declared type, such as an int where `float` is declared, is refused. The other backends do not refuse it; Go and LLVM also do not convert an int argument to a float parameter.

- [ ] **C int arithmetic checks cost up to 17% in tight loops.** A multiply-accumulate loop (`t = (t * 31 + i) % 1000003`, 10^8 iterations) takes 0.47 s against 0.40 s unchecked. Range analysis could drop checks whose operands are provably small.

- [ ] **`break` and `continue` pass validation, but only C translates them.** C++, Rust, Go and OCaml refuse them during generation. A for target read after its loop has the same gap: C keeps its last value (`c45`), the other backends are unaudited.

- [ ] **Go does not build a list literal with an expression in it.** `[n + 1, n + 2]` and `[n, n + 1]` emit `[]interface{n + 1, ...}`. A list of names or literals builds.

- [ ] **`**=` is translated only by C, LLVM and Haskell.** C++ builds and prints a wrong value (`3 **= 2` gives `2`); Rust, Go and OCaml fail to build. TypeScript is unaudited.

- [ ] **LLVM uses the return value of `main` as the exit status**, so `main() -> int` returning non-zero fails where CPython exits 0.

- [ ] **Function names that are target keywords are not escaped.** A Python function named `mod` does not compile in Rust (`expected identifier, found keyword`).

- [ ] **The bounds prover leaves nested and attribute subscripts UNKNOWN.** Element lengths are not tracked, so `m[i][j]` and `self.items[i]` are never proved, and strict mode rejects them. Loop invariants are limited to counters changed only by `+=`/`-=` a constant.

- [ ] **Reassigning a container parameter does not compile in Rust.** Rust assigns `vec![...]` to a `&mut Vec` parameter. C translates a rebound parameter and refuses one both mutated and rebound (`c115`).

- [ ] **OCaml container parameters do not compile**: dicts are emitted as `[]` and indexed with `d.(k) <- v`, and `append` rebinds a local. Haskell refuses mutated array parameters outright.

- [ ] **Haskell `main` cannot append to a list or print a dict value.** `xs.append(4)` emits `xs = xs ++ [4]` inside a `do` block (parse error); `print(d["a"])` on a `dict[str, int]` is an ambiguous `printValue` type.

- [ ] **Haskell functions other than `main` cannot print.** `print` outside `main` is now refused; a `None`-returning function would need an `IO ()` type and a `do` block.

- [ ] **Rust set comprehensions over `range(a, b)` do not compile**: the map closure is `|x| x` over `&i32`, producing `HashSet<&i32>`. One-argument `range` emits `|&x| x` and works.

- [ ] **LLVM `print(len(xs))` fails**: "Print for type IRDataType.VOID not implemented".

- [ ] **Fused `a * b + c` is unaudited outside C.** On arm64 it changes the last digit of a float result. C builds with `-ffp-contract=off` (`c722`).

- [ ] **Dict iteration order is unaudited in Haskell and OCaml.** Haskell's `Data.Map` iterates in key order, not insertion order. LLVM, C++, Rust and Go record insertion order.

- [ ] **`multigen check` omits a constraint diagnostic's remediation.** A two-`for` comprehension reports only "Validation failed for Comprehensions"; the constraint that names the cause ("One `for` clause per comprehension") is in `remediation` and never printed (`c96`).

- [ ] **`.items()` unpacking is narrower on some backends.** LLVM accepts only `dict[int, int]` in comprehensions (and no string-keyed maps anywhere); Go rejects a loop name already bound outside the loop; Rust rejects mutating the dict inside its own loop. Each refuses rather than miscompiles.

- [ ] **The validator still admits shapes some converters cannot build**: C++ comprehensions inside class methods emit `[](x)` lambdas; Rust's non-`.items()` tuple-target comprehension path emits unbound names (unreachable through the validator).

- [ ] **`Enum` members are silently discarded by six backends** at the emitter level (C++, Go, Haskell, OCaml, Rust, TypeScript emit an empty type). The validator blocks enums upstream, so this is reachable only through direct emitter use.

- [ ] **Haskell refuses `try`/`except` and `with`.** `catch` and `bracket` run in IO, and the forms the converter emitted did not build in pure functions or in `main`. Supporting them needs variables assigned in the body to stay visible after it, and a typed `fromException` per handler.

- [ ] **TypeScript represents Python `int` as `number`**, losing precision above `2**53`, and its builder passes `--no-check`, so generated type errors are never caught.

## C: refused forms (feature requests)

Each form below is refused with a diagnostic, so none gives a wrong answer. They do not block exit criterion 5 (`docs/dev/c-exit-criteria.md`).

- [ ] **C refuses `bool` keys in dicts.**

- [ ] **C refuses `get(k)` without a default on a dict that no annotation in the program types (`c297`).**

- [ ] **C refuses a comprehension over a set whose result may depend on the set's order**: a dict comprehension; a list comprehension or `list(s)`, unless `sorted`, `sum`, `min`, `max` or `len` consumes it; float elements in the first four (`c264`); and an element that may raise, if the module has a `try` (`c263`). `any()` and `all()` over a set refuse any condition that may raise (`c258`). `sorted`, `min` and `max` of a set with `key=` are refused, because equal keys keep the set's order (`c271`, `c277`), unless the key includes the element itself, as in `key=lambda w: (len(w), w)` (`c285`).

- [ ] **C refuses `--prefer container_mode=generated`.** Its templates fell behind the converter: list, dict and set programs failed to build. Support needs the templates brought level with the runtime containers, and tests that build in this mode.

- [ ] **C counts a generator expression as part of its function**, where CPython counts it as a call, so a recursion through `sum(f(x) for ...)` may go about twice as deep before `RecursionError`.

- [ ] **C refuses common methods and forms.** Each is refused with a diagnostic, so no answer is wrong, but ordinary programs stop at them: unions other than `T | None` (`c296`); `is` between two values that may be None (`c295`), and `None in xs`; a mutable or computed default value (`c282`); `except AttributeError`; a tuple slice, `+` or variable index (`c308`, `c314`), `f(**a, **b)` (`c678`), `**kwargs` with values of several types, a list after `*` for parameters with defaults (`c449`), `**rest` in a `match` pattern (`c443`), and `tuple[int, ...]` (`c310`); a sort key that changes an object (`c272`), or a tuple key that prints (`c286`); an augmented assignment to a slice (`c704`), `zip(*rows)`; an override that adds parameters (`c350`), two base classes (`c349`), `IntEnum` and the other enum kinds (`c407`); a file that is stored, returned or opened outside `with` (`c464`), and a file parameter that may be None (`c479`), `f.read(n)`; `t[k] /= v` (the shared validator cannot type a subscript target); a `for` loop over a concatenation or a set operator (the shared validator refuses it); `s.pop()` of a set; `reversed()` that is kept, or of a dict (`c328`); `n + (a < b)`; a `for` loop over a generator function's call; a `for` loop over a set of tuples that reads them, unless over `sorted()`; `Callable[..., R]`, a function value that is printed or used as a key, a lambda over a comprehension's variable (`c637`-`c642`), `partial`, `reduce` and `lru_cache`; an `__iter__` that is a generator, a slice of an instance, and a `__hash__` that computes (`c524`).

- [ ] **C refuses some imports of local files**: inside a function, a class whose name two files use, `from m import n` where `n` changes later, and a file named like a standard module. Only the C backend merges local files.

- [ ] **C refuses an int literal in a container of floats.** `[(0, start)]` for `list[tuple[float, str]]` and `{"a": 0}` for `dict[str, float]` need `0.0`. `heapq.merge`, `dict(<list of pairs>)`, `dataclasses.replace` and `isinstance(x, str)` are refused too.

- [ ] **C refuses `==` of containers of two types (`c605`), `<` of lists, and dict comprehensions with float keys** (`c156`).

- [ ] **C reads a bare `list`, `dict` or `set` annotation as holding `int`** unless a literal value, or for a dict a store, gives the type (`c158`, `c214`). A non-int element is refused with a hint to name the element type (`c159`). Inferring the element type from appends, arguments and returns would accept more programs.

- [ ] **C `int(s)` and `float(s)` accept ASCII digits only.** CPython reads other decimal digits, such as Arabic-Indic ones. The program stops on them (`c397`).

## Low

- [ ] **Direct compilation discards compiler stderr.** The pipeline reports only `Direct compilation failed`; diagnosing it means rerunning the toolchain by hand.

- [ ] **`scripts/test_llvm_memory.sh` cannot detect the failures it looks for.** AddressSanitizer output goes to `*_asan.log` via `log_path` but the script greps `*_output.txt`. Its `((passed++))` also returns 1 under `set -e`, aborting on the first successful benchmark.

- [ ] **`make test-benchmark` invokes `tests/benchmarks.py`, which does not exist.**

- [ ] **`ASTAnalyzer` reports Enum members as undeclared globals** (`Global variable 'IDLE' used without type annotation declaration`), for backends other than C.

- [ ] **`BoundsChecker.analyze` finds nothing when given a Module node** -- it reports "Analyzed 0 memory regions" and misses even `a[5]` on a 3-element list. It works when handed a `FunctionDef`, which is what the pipeline passes.

- [ ] **Reusing one `LLVMEmitter` for a second module** raises `DuplicatedNameError`; the module is never reset between calls.

- [ ] **The validator rejects plain classes that the C backend translates correctly.** `class Point:` with an `__init__` fails on the missing `self` annotation and `__init__` return type, while C emits a working `typedef struct Point` and `Point_new`. Needs a decision on the method contract before it can be fixed.
