# Supported Python Syntax

MultiGen translates a statically analysable subset of Python. This page is the
contract for that subset: what the frontend accepts, what it reports, and what
it refuses.

Two things decide the outcome for a given construct:

- **The feature rule** says what the construct means and how well the backends
  support it. Rules are declared in `multigen.frontend.subset_validator`.
- **The validation profile** says whether that level of support is good enough.
  `portable` reports weakly supported constructs and continues; `strict-static`
  fails on them.

Check a file against a profile with:

```bash
multigen check --profile strict-static program.py
multigen check --format json program.py
```

The same profile applies during translation, via `--profile` on `convert` and
`build`, or `PipelineConfig(validation_profile=...)`. Without one, `--target c`
uses the `c` profile and every other target uses `portable`. Validation runs in
phase 1, so a rejected construct never reaches a backend.

A backend profile can accept a form the shared rules refuse, when that backend
translates it (`permitted_forms`). The `c` profile accepts `try`/`else`,
`except (A, B)`, a `for` loop over a function call, a literal negative index, and
a lambda as the `key=` of `sorted()`, `min()`, `max()` or `.sort()`, and
`Optional[T]` or `T | None` where `T` is `int`, `float`, `bool`, `str`, a list, dict or
set, or a class of the module, not a NamedTuple.
The lambda may return a tuple. A dataclass field may hold an instance.

The `c` profile also accepts tuples:

- A tuple has a fixed number of elements, at least one: `tuple[int, str]`, not `tuple[int, ...]`.
- `a, b = b, a`, `for i, x in enumerate(xs)` and `for x, y in zip(xs, ys)`, in loops and comprehensions.
- Constant indexes, `len`, comparisons, printing, and storage in lists, dicts, fields and `T | None`.
- Sorting and searching lists of tuples.
- As dict keys and set elements, if made of `int`, `float`, `bool`, `str` and such tuples.

Slices, `+`, `*`, a variable index and `is` are refused. Bind the parts to names instead.

C uses a list, dict or set where a call or literal makes it: `sorted(xs)[0]`, `f(x).append(1)`,
`f(x)["k"] += 1`, `["no", "yes"][flag]`. `d.keys()`, `d.values()` and `d.items()` must be read at once,
as in a loop, `len` or `in`; `list(d.keys())` keeps one.

C sets take `|`, `&`, `-`, `^`, their in-place forms, `==`, `<=` and `<`, and the methods of the same meaning,
which accept any iterable. `copy()` works on lists, sets and dicts. `reversed()` takes a list, `str` or
`range`, and must be read at once; `list(reversed(xs))` keeps the result.

### Classes in C

A class may inherit from one class of the module, and from `ABC`:

- Fields, methods and defaults are inherited; `super().m()` and `Base.m(self)` call the base's method.
- A subclass instance fits wherever its base is declared, and calls reach its own methods.
- `isinstance(x, C)` gives access to the fields of `C`, where `x` is a name and the test holds.
- `@abstractmethod`, `NotImplementedError`, `type(x).__name__`, dataclass inheritance.
- `print`, `str` and f-strings call `__str__` or `__repr__`; `==` calls `__eq__`.
- Static methods, class methods, `@property` and its setter.
- Class attributes, read and assigned through the class. A subclass may give one another value.
- Exception classes that inherit from a supported exception, with fields and methods; `raise X from e` drops the cause.

These are refused:

- Two base classes.
- `Sub.x = v` where only a base defines `x`, and `super()` in a class method.
- An exception with fields whose `__init__` takes several arguments and does not call `super().__init__(text)`.
- `e.field` where the handler names a built-in exception, or a class that has no such field.
- An override with other parameters or another return type; the return type may be a subclass.
- An `__init__` that does not always call `super().__init__()`, or that calls a method which reads a field set later.
- A `list[Circle]` where a `list[Shape]` is declared. Annotate the list as `list[Shape]` when it is made.
- `==` of a dataclass that has subclasses, and implicit calls of `__len__`, `__bool__` or `__lt__`.

A method that no subclass overrides is called directly. An overridden one costs a comparison per class.

### `Enum` in C

- `C.A`, `C(value)`, `C["A"]`, `for c in C`, `list(C)`, `len(C)`; `.name` and `.value`; `==`, `is` and `in`.
- Values are constants of one type: `int`, `str`, `float`, `bool` or a tuple. `auto()`, `@unique` and two names for one
  value work.
- Methods, properties, class and static methods, and an own `__str__` or `__repr__`.
- Members are dict keys, set elements, tuple elements and default values. A set of them is not iterated over.

Members of an `IntEnum`, `StrEnum`, `(int, Enum)` or `(str, Enum)` are also ints or strings:

- They work in arithmetic, comparisons with plain values, indexes, dict lookups, `sum`, `sorted`, `max`, `join` and `str` methods.
- A function with an `int` or `str` parameter takes a member if it only computes with the parameter.
- Storing a member as an `int` or `str`, as in `xs: list[int] = [Level.LOW]`, is refused: its `repr` differs. Use `.value`.
- `str()` and f-strings of a `(str, Enum)` give `C.A`, as in Python 3.12 and later.

`Flag`, `__init__` in an `Enum`, special methods other than `__str__` and `__repr__` in these kinds, `C.__members__` and `value in C` are refused.

### Module variables and statements in C

A scalar bound once is a C constant. Any other module variable is set in the source's order when `main` starts,
and functions read it, change it, or assign it after `global`.

- The value may be any expression: a literal, a call, an instance, another variable.
- An annotation is needed only for an empty container, a comprehension and `None`.
- `X: Final = v`, `A, B = 1, 2` and `A = B = 1` are accepted.

Any other statement may stand at module level: loops, `if`, `try`, calls, stores such as `TABLE["a"] = 1`. A script
needs no `main`. The body of `if __name__ == "__main__":` may be any statements. In a module with such statements, a variable that no function uses is a C local, so its loops are as fast as
those of a function.

These are refused:

- A value that runs a function which uses a name bound later in the module.
- `global x` where the module's top level gives `x` no value.
- A name that only one path binds, as in `if x: K = 1`, if a function uses it.
- A `with` or `:=` that binds a global variable, and a `for` or `a, b = ...` that binds one which has no type yet.
- A definition or import inside a statement.

### Chained comparisons in C

`a < b <= c` works with every operator, and with any operands that the single comparisons accept. Each operand is
evaluated at most once, left to right, and only while the comparisons hold.

### Starred targets in C

`first, *rest = xs` works for a list, `str`, tuple or literal, nested, in loops and in comprehensions over tuples. `rest`
is a new list. A starred target takes at least one element of a tuple, and all it takes have one type. It is refused as a
target of a loop over `enumerate()` or `zip()` itself; `for i, (a, *b) in enumerate(xs)` works.

### Parameters and `*` in C

Functions, methods and constructors take keyword-only parameters, positional-only parameters and `*args: T`. `f(*xs)`,
`print(*xs, sep=", ")`, `[*xs, 1]` and `{*xs, 1}` work. A list after `*` in a call may fill `*args`, or all the parameters
that are left if none has a default; a wrong length raises `TypeError`. A tuple may stand anywhere. These are refused:

- `**kwargs` and `f(**d)`.
- A use of `args` that shows it is a tuple, such as `print(args)` or `return args`. Use `list(args)`.
- `*` in a tuple, and in calls of builtins other than `print`, such as `max(*xs)`.
- A tuple in `print(*t)` or `[*t]`, unless it is a variable whose elements have one type.

### `match` in C

`match` accepts every kind of pattern: constants, `Color.RED`, captures, `_`, `|`, `as`, guards, `[a, *rest]`, `(x, y)`,
`{"key": p}`, `Point(x, y=0)` and `int()`. The subject may be any expression. Inside a case for a class, the subject has
that class, as after `isinstance`. These are refused:

- A pattern that the type of the subject never matches, such as `case str():` for an `int`, or three parts for a pair.
- `**rest` in a dict pattern.
- `list(xs)` and the like with more than one pattern, and classes that the module does not define.

### Comprehensions in C

A comprehension may have several `for` clauses, each with its own `if`: `[v for row in grid for v in row]`. An inner
`for` over a set is refused where the result shows the order of the set, as an outer one is.

### `:=` in C

`name := value` works in tests, loops, `and`/`or`, conditional expressions, comprehensions, calls and f-strings. These
are refused:

- `:=` in a lambda, a default value or the body of a class.
- `n += (n := 3)`, `d[k] = len(k := "b")` and `xs.append(xs := ys)`, which rebind a name the statement also uses.
- `x := []` and `x := None`, unless `x` has a type already.

### `sys.exit` in C

`sys.exit(x)`, `exit(x)`, `quit(x)` and `raise SystemExit(x)` may stand anywhere, with an `int`, `bool`, `str`, `None` or no
argument. `finally` blocks run, `except Exception` does not catch it, and `except SystemExit` and a bare `except` do. A `str`
goes to stderr with status 1. A function may return `NoReturn`. `sys.exit` as a value, `e.code` and a class that inherits
from `SystemExit` are refused.

### `assert` in C

A failed `assert x, m` raises `AssertionError(m)`. `m` is evaluated only on failure. `except AssertionError` and
`raise AssertionError(...)` are accepted.

### `try/finally` in C

`finally` runs after the body, a handler, `return`, `break`, `continue` and an exception. A `return` inside it
replaces the pending one. It does not run when the program stops for a value C cannot represent, such as an
integer beyond 64 bits.

### `str` methods in C

`capitalize`, `center`, `count`, `endswith`, `find`, `index`, `join`, `ljust`, `lower`, `lstrip`, `partition`,
`removeprefix`, `removesuffix`, `replace`, `rfind`, `rindex`, `rjust`, `rpartition`, `rsplit`, `rstrip`, `split`,
`splitlines`, `startswith`, `strip`, `swapcase`, `title`, `upper`, `zfill`, and `isalnum`, `isalpha`, `isascii`,
`isdecimal`, `isdigit`, `islower`, `isnumeric`, `isspace`, `istitle`, `isupper`.

Case and character classes follow Unicode 15.1, the version of CPython 3.13. `float(s)` and `int(s)` read ASCII
digits only. `s * n` and `[x] * n` work; the elements of a repeated list are names or constants.

## Constructs with no rule

The validator is an allowlist. A construct that no rule classifies is rejected
rather than passed through, because a backend given an unclassified construct
may drop it silently. `async def`, `await`, `global` (which the `c` profile accepts), `nonlocal`,
the walrus operator `:=` (which the `c` profile accepts), starred targets (likewise) and `del` are rejected on these grounds.

## Type annotations versus values

Some node types mean different things by position. `dict[str, int]` and
`(3, 4)` are both tuples to Python's parser, but the first is type syntax every
backend handles and the second is a runtime value that only the C and TypeScript
backends build. Rules that describe runtime constructs are not applied inside
type annotations.

<!-- BEGIN GENERATED: feature-support -->

<!-- Generated from the feature registry. Do not edit by hand:
     run `make docs-syntax` after changing a rule or a profile. -->

### Profiles

| Profile | Description |
|---|---|
| `portable` | The common subset across the supported targets. Reports weakly inferred types and experimental features without failing on them. |
| `strict-static` | The conservative statically translatable subset. Fails on anything whose type could not be established, on any construct that is only experimentally supported, and on generators and exceptions, whose semantics the backends do not fully model. |

A feature is **accepted** when a profile allows it, **warned** when it is
reported but not fatal, and **rejected** when it fails validation.

### Feature support

| Feature | Tier | Declared status | portable | strict-static | Notes |
|---|---|---|---|---|---|
| Arithmetic Operations | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Basic arithmetic and comparison operations |
| Basic Types | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Basic Python types: int, float, bool, str |
| Control Flow | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Basic control flow: if/else, while, for over range(), a container or a method call, assert. The `c` profile also accepts a for over a function call, an element or a slice |
| F-Strings | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | F-string literals for string formatting. Format specs: .Nf, d, x, X, o, e, E, %; No conversion flags (!r, !s, !a) |
| Function Calls | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Static function calls (no eval/exec) |
| Function Definitions | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Type-annotated function definitions. Must have type annotations; No decorators except allowed ones |
| Variable Declarations | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Annotated variable declarations |
| Context Managers | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | Basic with statement for file I/O (single context manager). Single context manager only; File operations only; Requires 'as' binding |
| Data Classes | 2 - structured | FULLY_SUPPORTED | accepted | accepted | Dataclasses mapped to C structs |
| Dict Items Unpacking | 2 - structured | FULLY_SUPPORTED | accepted | accepted | `for k, v in d.items()` in loops and comprehensions; no tuple value is built |
| Enumerations | 2 - structured | PLANNED | rejected | rejected | Python enums mapped to C enums |
| Exception Handling | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | try/except on the built-in exception names, raised as `raise ValueError(...)`. `else`, `finally`, `except ... as e` and `except (A, B)` are refused: no backend translates them correctly. The `c` profile accepts `else`, `finally`, `except (A, B)`, and `as e` where `e` is read as text. No exception chaining (raise ... from ...); No else or finally clause; No except ... as name; No tuple of exception types; Only built-in exception names, raised with a call |
| Generator Expressions | 2 - structured | FULLY_SUPPORTED | accepted | accepted | Generator expressions normalized to list comprehensions (eager collection) |
| Generator Functions | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | Generator functions with yield/yield from (eager collection to list). No .send() or .throw() |
| Lists | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | Lists as arrays with size tracking. The `c` profile also accepts `del xs[i]` and `del d[k]`. Fixed size or bounded growth; Homogeneous element types |
| Named Tuples | 2 - structured | FULLY_SUPPORTED | accepted | accepted | NamedTuple classes mapped to C structs |
| Tuples | 2 - structured | NOT_SUPPORTED | rejected | rejected | Tuple values are not translatable; tuples in type annotations are |
| Union Types | 2 - structured | EXPERIMENTAL | warned | rejected | Union types as tagged unions |
| Yield From | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | yield from for extending accumulator with iterable (eager collection). Function calls, range(), and variables only; No .send() or .throw() |
| Comprehensions | 3 - advanced | FULLY_SUPPORTED | accepted | accepted | List, dict, and set comprehensions converted to C loops with STC containers. The `c` profile accepts several `for` clauses. One `for` clause per comprehension |
| Generic Types | 3 - advanced | PARTIALLY_SUPPORTED | accepted | accepted | Generic types via monomorphization (not supported by the LLVM backend) |
| Pattern Matching | 3 - advanced | PLANNED | rejected | rejected | Python 3.10+ match statements |
| Duck Typing | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | Duck typing requires runtime type checks |
| Lambda Functions | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | Lambda functions require function pointer support |
| Metaclasses | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | Metaclasses require runtime introspection |
| Negative Indexing | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | Index from the end with len(xs) - k: only C translates xs[-k], and the `c` profile accepts it |
| True Division (/ or /=) Into An Int | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | `/` yields a float, which an int variable cannot hold: annotate the target float or use `//` |

### Diagnostic identifiers

These are stable and append-only: they appear in `--format json` output
and are safe to filter on.

| Identifier | Meaning |
|---|---|
| `STATIC.ANALYSIS_ERROR` | Analysis error |
| `STATIC.ANALYSIS_WARNING` | Analysis warning |
| `STATIC.BACKEND_UNSUPPORTED` | Backend unsupported |
| `STATIC.CONSTRAINT_VIOLATION` | Constraint violation |
| `STATIC.CONTEXT_MANAGER_BINDING` | Context manager binding |
| `STATIC.EXCEPTION_CHAINING` | Exception chaining |
| `STATIC.EXCEPTION_FORM` | Exception form |
| `STATIC.EXPERIMENTAL_FEATURE` | Experimental feature |
| `STATIC.FEATURE_NOT_IMPLEMENTED` | Feature not implemented |
| `STATIC.FSTRING_CONVERSION_FLAG` | Fstring conversion flag |
| `STATIC.FSTRING_FORMAT_SPEC` | Fstring format spec |
| `STATIC.LOW_CONFIDENCE_TYPE` | Low confidence type |
| `STATIC.MISSING_RETURN_ANNOTATION` | Missing return annotation |
| `STATIC.MULTIPLE_CONTEXT_MANAGERS` | Multiple context managers |
| `STATIC.SYNTAX_ERROR` | Syntax error |
| `STATIC.UNANNOTATED_PARAMETER` | Unannotated parameter |
| `STATIC.UNKNOWN_TYPE` | Unknown type |
| `STATIC.UNRECOGNIZED_CONSTRUCT` | Unrecognized construct |
| `STATIC.UNSUPPORTED_DECORATOR` | Unsupported decorator |
| `STATIC.UNSUPPORTED_FEATURE` | Unsupported feature |
| `STATIC.UNSUPPORTED_YIELD_FROM` | Unsupported yield from |

Universal constraint checks keep their own codes under the `CONSTRAINT.` prefix.

<!-- END GENERATED: feature-support -->
