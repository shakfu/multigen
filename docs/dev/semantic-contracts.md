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

## Dict and set iteration order

Dicts iterate in insertion order. A loop over a set is accepted only when its result
does not depend on iteration order; CPython's set order is not reproduced.
See the C entries in `CHANGELOG.md` and fixtures `c24`-`c28`.
