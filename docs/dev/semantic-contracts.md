# Semantic contracts

Decisions on Python semantics that a static target cannot reproduce exactly.
Each applies to every backend. A frozen backend that deviates gets a `TODO.md` entry.

## Integer overflow

**Contract.** A Python `int` is a 64-bit signed integer. An operation whose exact result
falls outside [-2^63, 2^63 - 1] stops the program:

- stderr gets `OverflowError: <message>`;
- the exit status is 1;
- `try`/`except`, bare `except:` included, does not catch it.

An int literal outside the range is refused before code generation.

**Why stop, not raise.** CPython raises nothing here; it computes the exact value.
A catchable exception would let a handler run, and a bare `except:` would catch it.
The program would then go on to print values CPython never prints.
Stopping keeps "the output matches CPython, or the program stops" true for every program.
Exit status 1 matches CPython where CPython itself raises `OverflowError`, as for `int(float("inf"))`.

**Alternatives rejected.**

- Wrapping (C before this contract, Go, OCaml, LLVM): prints wrong values silently.
- Arbitrary precision: exact, but every int operation allocates, and every backend needs a bignum runtime.
  Reconsider if programs that need it appear.
- A catchable `OverflowError`: see above.

**What is checked (C).**

- `+ - *` and unary `-`, including augmented assignment to locals and fields.
- `<<`, plus `//` and `**`.
- `abs()` and `sum()` of a `list[int]`.
- `int()` of a `str` or `float`, and `round()`.

`%`, `&`, `|`, `^`, `~` and `>>` cannot overflow; `>>` and `<<` follow Python for
negative and large counts. A `range()` whose next value would pass 64 bits ends,
as Python's does. Fixtures: `c29`-`c42` in `tests/fixtures/differential_c/`.

**Consequence.** A loop over a set accepts int accumulation (`c26`) because, under this
contract, its result is either order-independent or the program stops. Overflow of an
intermediate sum can depend on order; then one order stops where another does not, but
neither prints a wrong value.

## Float OverflowError

Where CPython raises `OverflowError` for a float result, C stops the program the same way:
a float `**` and the `math` functions `exp`, `exp2`, `expm1`, `sinh`, `cosh` and `pow`
("math range error"). CPython lets a handler catch these; C has no catchable `OverflowError`.
A program that catches one therefore stops in C where CPython runs the handler.
Fixtures `c47`, `c51`.

## Values C cannot represent

A result whose Python type the expression cannot hold stops the program the same way:
`multigen: <message>` on stderr, exit status 1, not catchable. Cases: a negative float to a
non-integer power, which is complex; int `**` with a negative exponent, which is a float;
`sum()` of an empty `list[float]`, which is the int `0`. Fixtures `c48`, `c49`, `c55`.

## A value whose type differs from the declared type

**Contract.** A value stored where the program declares a type must have that type; otherwise it
is refused before code generation. `int`, `float`, `bool` and `str` are distinct: an int is not a
float and a bool is not an int. `float(...)`, `int(...)` and the other conversions are accepted.
The slots are a parameter, a return, an annotated or plain assignment, a field, a list or set
element, a dict key or value, and an `append` or `add`. Containers compare by element type:
a `list[int]` is not a `list[float]`.

**Why refuse.** CPython does not convert the value: `x: float = 1` leaves `x` an int, and
`print(x)` prints `1`. A typed target holds the declared type: C printed `1.0` for that int,
`1` for `True` in an `int`, and `2` for `2.5` in an `int`. A `str` in an `int`, and most
mismatched containers, failed to build; a `dict[str, int]` passed as `dict[str, float]` read
its ints as floats.

**Alternatives rejected.**

- Converting to the declared type: prints what CPython does not.
- A runtime value tagged with its type: every operation would branch on the tag.

**Cost.** PEP 484 lets an int stand in for a float and a bool for an int, so some programs mypy
accepts are refused: `total: float = 0` must become `total: float = 0.0`. Fixtures: `c116`-`c132`
and `c136`-`c143` refused, `c133` accepted. `make test-c-matrix` crosses each value type with
each slot type and storing context.

## Dict and set iteration order

Dicts iterate in insertion order. A loop or comprehension over a set is accepted only when its result
does not depend on iteration order; CPython's set order is not reproduced.
See the C entries in `CHANGELOG.md` and fixtures `c24`-`c28`.
