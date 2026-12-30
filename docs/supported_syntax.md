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
lambdas and nested functions, and
`Optional[T]` or `T | None` where `T` is `int`, `float`, `bool`, `str`, a list, dict or
set, or a class of the module.
A lambda that is a `key=` may return a tuple. A dataclass field may hold an instance.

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
- Operators, builtins and `print` call the class's special methods; see the next section.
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
- `==` of a dataclass that has subclasses.

A method that no subclass overrides is called directly. An overridden one costs a comparison per class.

### NamedTuples in C

A `NamedTuple` class may have defaults, methods, properties and fields of any type C holds. Its values may be stored in
lists, dicts, sets, fields and `T | None`. They work as tuples do: `p[0]`, `x, y = p`, `for x, y in points`, `len(p)`,
`==` and `<`, also with a tuple such as `(1, 2)`, `f(*p)`, sorting and `match`. `_replace`, `_asdict` and `_fields` work
too. These are refused:

- A default that is a list, dict, set or call: Python shares one object among all instances.
- `__len__`, `__iter__`, `__getitem__`, `__contains__`, `__bool__`, `__hash__` and comparisons that the class defines.
- A subclass of a `NamedTuple` class, `_make`, slices, `p + q` without `__add__`, and `isinstance(p, tuple)`.
- `_replace` with values that have effects, or of every field of a tuple that a call returns. Bind them to names first.
- Passing a `NamedTuple` where a plain tuple is declared.

### Special methods in C

The types decide which method an operator calls, so each is a direct call in C:

- Arithmetic, `@`, bitwise and shift operators, their reflected (`__radd__`) and in-place (`__iadd__`) forms, `-x`, `+x`, `~x`.
- `<`, `<=`, `>`, `>=`, `==`, `!=`, with `return NotImplemented` for another class, and `@total_ordering`.
- `sort`, `sorted`, `min` and `max` of instances, by `__lt__` or `__gt__`; `in`, `index`, `count` and `remove`, by `__eq__`.
- `len(x)`, `abs(x)`, `int(x)`, `float(x)`, `bool(x)`, `if x`, `x(...)`, `x[k]`, `x[k] = v`, `x[k] += v`, `del x[k]`, `v in x`.
- `for v in x`, `list(x)`, `sum(x)` and the like, where `__iter__` is `return iter(xs)` for a list, dict or `str`.
- `print`, `str`, `repr` and f-strings, also for instances in lists, dicts and tuples.

`@dataclass` generates `__repr__`, `__eq__` and, with `order=True`, the comparisons. `eq`, `repr`, `frozen`, `unsafe_hash`,
`__post_init__`, and `field()` with `init`, `repr`, `compare`, `default` and `default_factory` have their effect.

Instances are dict keys and set elements in three cases:

- The class defines neither `__eq__` nor `__hash__`. Two instances are then different keys.
- It is a dataclass with `frozen=True` or `unsafe_hash=True`, and its compared fields are themselves keys.
- It defines `__eq__`, and `__hash__` as `return hash((self.a, self.b))`, `return hash(self.a)` or `return self.a`. Only
  constructors may set these fields.

`sorted()` of a set stops the program if `__lt__` leaves two elements unordered, as CPython's set order would show.

These are refused:

- `__del__`, `__ne__`, `__new__`, `__next__`, `__getattr__`, `__setattr__`, `__format__` and other special methods; `hash(x)`.
- An `__iter__` that is a generator, a loop over a class that defines only `__getitem__`, and a slice of an instance.
- A method that prints or changes an object, where `sort`, `in`, `if x`, a key or a list calls it.
- `a + b` where a subclass of the class of `a` has its own `__radd__`, which Python calls first.
- An assignment to a field of a frozen dataclass.
- A dataclass with subclasses as a key, and `min()` or `max()` of a set of instances with their own `__lt__`.
- A parameter of type `object`, except the operand of a comparison.

### Functions as values in C

`Callable[[int, str], bool]` types a parameter, variable, field, return value or element. Import it from `typing` or
`collections.abc`. An alias such as `Handler = Callable[[str], None]` works.

- A value is a function of the module, a nested function, a lambda, a bound method (`log.add`, `items.append`), a method read
  from its class (`str.upper`, `Shape.area`), a class, or a builtin such as `len` or `max`.
- Nested functions and lambdas read the variables around them when they run, as in Python. `nonlocal` works.
- `==`, `is` and `in` compare functions as Python does, so `handlers.remove(self.on_key)` works.
- `map(f, xs)` and `filter(f, xs)` as the source of a loop, or in `list()`, `sum()`, `sorted()`, `join()` and similar.
- `@d` and `@d(3)` on a function of the module, if the module defines `d`. `@wraps(f)` inside `d` is ignored.
- `f = lambda x: x + 1` takes its types from the first call of `f`. Without one, annotate `f`.

These are refused:

- `Callable[..., R]`, a keyword argument in a call of a function value, printing one, and one as a dict key or set element.
- A lambda that reads the variable of the comprehension around it. Write `lambda i=i: ...`, or use a loop.
- `[g(x) for x in xs]` if the nested function `g` reads an outer `x`, and `g(n := 5)` if `g` reads `n`.
- Two definitions of one nested function, a default of a nested function that is not a constant, and decorators on nested
  functions and methods.
- `C.m` as a value if a subclass overrides `m`, `functools.partial`, `reduce` and `lru_cache`.
- A `sort` key that calls a function value, if a function of the same type in the module changes an object.

A nested function that is only called costs no more than a function of the module. One that is used as a value is an object, and
so is a variable that changes after a closure reads it.

### Types that C finds without an annotation

- `xs = []`, `d = {}`, `s = set()`: from what is stored in the variable or field, and from where it is returned or passed.
- `x = None`: `T | None`, if every other value of `x` has the type `T`.
- `x = d.get(k)`: `V | None`, for a dict of `V`.
- A bare `list`, `dict` or `set`, as in `def f(d: dict)`: from the values that the calls pass and the function returns.
- `[Dog(), Cat()]` holds the nearest class that both inherit from.

All values must have one type. `xs.append(1)` and `xs.append(2.5)` on one list are refused, for Python prints `[1, 2.5]`. A field
must get its first value directly in `__init__`.

### Nested containers in C

A list or a dict holds containers of any type, to any depth: `dict[str, dict[str, int]]`, `dict[str, set[int]]`,
`list[dict[str, int]]`, `list[list[list[int]]]`. As in Python, `row = d[k]` names the same object.

- `d[a][b] = v`, `d[a][b] += v`, `d[a] |= {x}`, `d.setdefault(a, {})[b] = v`, `for k, v in d[a].items()`.
- `==`, `!=`, `is`, `in`, `index`, `count` and `remove`. Two dicts are equal if they hold equal entries in any order.
- An empty literal takes its type from its annotation, the other elements, or the container it is compared with.
- `a or b` and `a and b` of two containers of one type.
- `sorted(d.items())`, `max(d.items())` and `min(d.items())`, which never compare the values of a dict.

These are refused:

- `==` of two containers whose types differ, such as `{"x": 1} == {"x": 1.0}`, and `<` of lists.
- A literal whose elements are of two types, such as `{"a": [1], "b": {}}`.
- Printing a container that holds sets, as CPython's set order is not reproduced. `sorted(s)` prints.

`==` compares two containers by value, so a NaN in one container never equals the same NaN object in another.

### Changing lists and dicts in C

- `del xs[i:j]` and `del xs[i:j:k]`, `xs *= n`, `a | b` and `a |= b` for dicts of one type, and `d.popitem()`.
- `xs[i:j] = ys` and `xs[i:j:k] = ys`, for a list, tuple display, comprehension, generator expression or `range()`. For a
  dict, set, str or tuple variable, write `list(ys)`.
- `max(*xs)`, `min(*xs, 0)` and `max(*xs, key=f)`. As in Python, fewer than two values raise `TypeError`. One value that is a
  str, list or instance stops the program: Python would read it as the iterable.
- `min` and `max` with `default=`, also with `key=`. The default has the type of the elements: `default=0.0` for floats.
  Assign the result of `default=None` to a variable annotated `T | None`.

These are refused:

- `xs[1:3] += ys`, and a slice as one of several targets, as in `a = xs[1:3] = ys`.
- `f().popitem()`: bind the dict to a variable first.
- `default=` in a lambda or in the iterable of a comprehension, unless its values are plain names or constants.

### `heapq`, type aliases and `os.remove` in C

- `heappush`, `heappop`, `heapify`, `heapreplace`, `heappushpop`, `nsmallest` and `nlargest` work on a list of `int`, `float`,
  `str`, tuples, or instances with `__lt__`. `merge`, and a `heapq` function used as a value, are refused.
- `Point = tuple[int, int]`, `Name: TypeAlias = str` and `type Pair = tuple[Name, int]` at module level name types. An alias
  that refers to itself, has type parameters, or is used as a value is refused.
- `os.remove(path)` and `os.unlink(path)` raise `FileNotFoundError` and the other `OSError`s with Python's text.

### An `int` where a `float` is declared in C

Python keeps the `int`: `print(x)` shows `3`, where a C `double` shows `3.0`. C converts it only if no use of the parameter,
variable, field or result can show the difference:

- Accepted uses: `/`, arithmetic with a value that is certain to be a `float`, comparisons, `f"{x:.2f}"`, `math.sqrt(x)`,
  `int(x)`, `(x - y) ** 2` inside one of these, and passing it to another such place.
- Refused: `print(x)`, `x * n`, `-x / 2` (0 would give `-0.0`), or storing it in a container. The diagnostic names the use.
  Write `3.0`, or `float(n)`.
- An int of more than 53 bits stops the program. The limit is lower where the program computes with such ints alone.

### `defaultdict`, `Counter` and `deque` in C

Import them from `collections`, or write `collections.deque`. Annotate a variable, parameter, field or return value with its
types (`deque[int]`, `defaultdict[str, list[int]]`), or leave out the annotation where an argument or a later use shows them:
`Counter(words)`, `deque([start])`, `d = defaultdict(list)` with `d[k].append(v)`.

- `defaultdict`: the factory is a type, class, function or lambda, as in `defaultdict(lambda: defaultdict(int))`. A place
  declared `dict[K, V]` that is given a `defaultdict` holds one.
- `Counter`: `most_common`, `elements`, `total`, `update`, `subtract`, `+`, `-`, `&`, `|`, their in-place forms and `==`, also with a dict.
- `deque`: every method and `maxlen`. `popleft` and `appendleft` take constant time on average. A loop raises `RuntimeError`
  if its body changes the length.
  Reading the text of the error from `remove` or `index` stops the program, as CPython 3.14 changed it.

These are refused:

- A factory that reads a local variable, or that a dataclass field gives a `maxlen` or contents.
- One place that holds both a `defaultdict` and a plain dict, and a subclass of the three.
- A comprehension over a deque that may change it, and `OrderedDict`, `ChainMap` and `namedtuple`.

A factory that is a function or lambda prints without its address: `defaultdict(<function <lambda>>, {...})`.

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
- An empty container and `None` need an annotation only if no later line shows the type.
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

### Programs of several files in C

`import helper`, `import helper as h`, `from helper import f as g`, `from helper import *`, packages and relative imports work
for files beside the program. All files become one C program. Each file runs once, at its first import, and
`if __name__ == "__main__":` in an imported file is skipped. Two files may use one name for different functions or
variables. `helper.level = 2` changes the variable for every file. Modules may import each other with `import a`. A refusal
gives the file and line.

These are refused:

- An import of a file inside a function, `if`, `try` or class, except under `if TYPE_CHECKING:` for a file that another
  import runs.
- `from helper import n`, if a function or another file gives `n` a new value. Write `helper.n`.
- `from a import f` where `a` is still running because it imports this file.
- A class whose name another file uses for something else, since `repr()` shows the name.
- A name that a file uses but only another file defines, which is a `NameError` in Python.
- A module as a value, a file with the name of a standard module, and an installed package.

### Variables without a value in C

A read of a variable that no statement has bound yet raises `UnboundLocalError`, or `NameError` at module level and in a
nested function, with CPython's text. Both can be caught. The converter adds a flag and a test only where some path to
the read does not bind the variable. In a tight loop they cost about 0.3 ns per pass.

- A read that comes before every binding is refused. This is mostly an assignment that needs `global x`.
- An annotation without a value, `x: int`, binds nothing.
- The name of `except ... as e` is not checked in this way: a read after the handler is refused.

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

- A use of `args` that shows it is a tuple, such as `print(args)` or `return args`. Use `list(args)`.
- `*` in a tuple, and in calls of builtins other than `print`, `min` and `max`, such as `zip(*rows)`.
- A tuple in `print(*t)` or `[*t]`, unless it is a variable whose elements have one type.

### `**` in C

`def f(a: int, **kw: str)` makes `kw` a `dict[str, str]`. `f(**d)` fills the parameters that are left from `d`, and `**kw`
takes the rest. A missing, unexpected or repeated name raises `TypeError` at run time. Reading its text stops the
program, because CPython versions differ. `{**a, "k": v}` and `dict(a, k=v)` build a new dict. These are refused:

- Values of several types: `**kw` needs one annotated type, and `Any` is refused.
- `f(**d)` where a required parameter has another type than the values of `d`. If a parameter with a default has another
  type, the program stops when `d` holds its name.
- `f(**a, **b)`: write `f(**(a | b))`.
- `**d` in a call of a builtin or of a function value.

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

### Text formatting in C

- f-strings take every format specification for `str`, `int`, `float` and `bool`: fill, alignment, sign, `#`, `0`, width,
  `,` or `_`, precision and type. A width or precision may be an `int` expression, as in `f"{s:<{w}}"`.
- `{x!r}`, `{x!s}` and `{x=}`. `!r` and `repr()` of an instance call its `__repr__`.
- `text % values`, with the values written as a tuple, a dict or one value that is not a tuple, and `text.format(...)`.
  `text` is a literal or a module variable that is bound once, to a literal.
- `hex`, `oct`, `bin`, `format(x, "spec")`, `divmod`, `pow` with two or three arguments, and `round(x, n)`.

These are refused: `!a` and `ascii()`, the types `c` and `n`, `#` with a float, `%c`, `%*d` and `%.3d`, and `text % t` for a
tuple `t`. A `.format()` that shows its values in another order than it is given them cannot have calls among them. A
negative computed width stops the program.

### Input and output in C

- `sys.argv` is a `list[str]`. `sys.argv[0]` is the path of the executable, where Python gives the script's.
- `input()` and `input(prompt)`. At the end of the input it raises `EOFError`.
- `sys.stdin`, `sys.stdout`, `sys.stderr` and a file that `with open(...) as f` opens: `read()`, `readline()`,
  `readlines()`, `write()`, `writelines()`, `flush()`, and `print(..., file=f, flush=True)`.
- `for line in f` and `for i, line in enumerate(f)` read one line at a time.
- A parameter annotated `TextIO`, `IO[str]` or `io.TextIOWrapper` takes a file or a standard stream, in functions,
  methods and constructors: `def show(rows: list[int], out: TextIO = sys.stdout)`. A function may read such a file or
  write it, not both.
- `with open(a) as f, open(b, "w") as g`. Each item needs `as`.
- `[g(line) for line in f]`, `list(f)`, `sorted(f)` and `"".join(f)` read the whole file first.
- `except OSError` (or `IOError`), `FileNotFoundError`, `PermissionError` and `EOFError`. `str(e)` is CPython's text.

These are refused:

- A file that is bound to another name, stored in a field or container, returned, or `None`, and `open()` outside `with`.
- A file given to a parameter that is not annotated as one, such as `Iterable[str]`. Give it `f.readlines()`.
- A comprehension over `f` that may stop early, by an exception or in `any()` or `all()`, when a later read could see
  the lines it left, in the same function or in one that calls it. Use `f.readlines()`.
- An assignment to `sys.argv` or `sys.stdout`, `read(n)`, `seek`, `isatty` and binary files.

Text must be UTF-8; other input stops the program with status 1.

### Recursion in C

A recursion deeper than the limit raises `RecursionError`, which `except RuntimeError` catches too. The limit is 1,000 calls,
counted as CPython 3.13 does. `sys.setrecursionlimit(n)` changes it, and `sys.getrecursionlimit()` reads it. A program that
sets the limit runs on a stack of up to 1 GB, and stops with status 1 if a recursion needs more.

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
| F-Strings | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | F-string literals for string formatting. Format specs: .Nf, d, x, X, o, e, E, %; No conversion flags (!r, !s, !a); The `c` profile accepts other specs, a computed width, !r and !s |
| Function Calls | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Static function calls (no eval/exec) |
| Function Definitions | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Type-annotated function definitions. Must have type annotations; `__init__` may leave out `-> None`; No decorators except allowed ones |
| Variable Declarations | 1 - fundamental | FULLY_SUPPORTED | accepted | accepted | Annotated variable declarations |
| Context Managers | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | Basic with statement for file I/O (single context manager). Single context manager only, except in the `c` profile; File operations only; Requires 'as' binding |
| Data Classes | 2 - structured | FULLY_SUPPORTED | accepted | accepted | Dataclasses mapped to C structs |
| Dict Items Unpacking | 2 - structured | FULLY_SUPPORTED | accepted | accepted | `for k, v in d.items()` in loops and comprehensions; no tuple value is built |
| Enumerations | 2 - structured | PLANNED | rejected | rejected | Python enums mapped to C enums |
| Exception Handling | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | try/except on the built-in exception names, raised as `raise ValueError(...)`. `else`, `finally`, `except ... as e` and `except (A, B)` are refused: no backend translates them correctly. The `c` profile accepts `else`, `finally`, `except (A, B)`, and `as e` where `e` is read as text. No exception chaining (raise ... from ...); No else or finally clause; No except ... as name; No tuple of exception types; Only built-in exception names, raised with a call |
| Generator Expressions | 2 - structured | FULLY_SUPPORTED | accepted | accepted | Generator expressions normalized to list comprehensions (eager collection) |
| Generator Functions | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | Generator functions with yield/yield from (eager collection to list). No .send() or .throw() |
| Lists | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | Lists as arrays with size tracking. The `c` profile also accepts `del xs[i]`, `del xs[i:j]` and `del d[k]`. Fixed size or bounded growth; Homogeneous element types |
| Named Tuples | 2 - structured | FULLY_SUPPORTED | accepted | accepted | NamedTuple classes with typed fields; C also takes defaults, methods and containers |
| Tuples | 2 - structured | NOT_SUPPORTED | rejected | rejected | Tuple values are not translatable; tuples in type annotations are |
| Union Types | 2 - structured | EXPERIMENTAL | warned | rejected | Union types as tagged unions |
| Yield From | 2 - structured | PARTIALLY_SUPPORTED | accepted | accepted | yield from for extending accumulator with iterable (eager collection). Function calls, range(), and variables only; No .send() or .throw() |
| Comprehensions | 3 - advanced | FULLY_SUPPORTED | accepted | accepted | List, dict, and set comprehensions converted to C loops with STC containers. The `c` profile accepts several `for` clauses. One `for` clause per comprehension |
| Generic Types | 3 - advanced | PARTIALLY_SUPPORTED | accepted | accepted | Generic types via monomorphization (not supported by the LLVM backend) |
| Pattern Matching | 3 - advanced | PLANNED | rejected | rejected | Python 3.10+ match statements |
| Duck Typing | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | Duck typing requires runtime type checks |
| Lambda Functions | 4 - unsupported | NOT_SUPPORTED | rejected | rejected | Lambda functions require function pointer support. The `c` profile accepts them |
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
