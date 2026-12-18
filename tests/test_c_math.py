"""C lowering of the math module.

Differential fixtures c50-c52 check values and errors against CPython; these tests pin the
lowering and the refusals.
"""

import re

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


def test_calls_lower_to_runtime_helpers() -> None:
    c_code = convert("""
import math

def f(x: float, n: int) -> float:
    return math.sqrt(x) + math.log(x, 2.0) + math.log(x) + math.pi + math.floor(x) + math.gcd(n, 4)
""")
    assert '#include "multigen_math.h"' in c_code
    for call in ("multigen_math_sqrt(x)", "multigen_math_log_base(x, 2.0)", "multigen_math_log(x)"):
        assert call in c_code
    assert "3.141592653589793" in c_code
    assert "multigen_math_floor(x)" in c_code
    assert "multigen_math_gcd(n, 4)" in c_code


def test_from_import_and_module_alias() -> None:
    c_code = convert("""
import math as m
from math import sqrt as root, inf

def f(x: float) -> float:
    return m.cos(x) + root(x) + inf
""")
    assert "multigen_math_cos(x)" in c_code
    assert "multigen_math_sqrt(x)" in c_code
    assert "HUGE_VAL" in c_code


def test_rounding_an_int_returns_it_unchanged() -> None:
    c_code = convert("""
import math

def f(n: int) -> int:
    return math.floor(n)
""")
    assert "return (n);" in c_code


def test_local_shadows_imported_name() -> None:
    c_code = convert("""
from math import e

def f() -> float:
    e: float = 1.5
    return e
""")
    assert "return e;" in c_code
    assert "2.718281828459045" not in c_code


@pytest.mark.parametrize(
    "code, message",
    [
        ("import math\ndef f(x: float) -> float:\n    return math.fsum(x)\n", "math.fsum is not supported"),
        ("from math import fsum\ndef f() -> int:\n    return 0\n", "math.fsum is not supported"),
        ("import math\ndef f(x: float) -> int:\n    return math.gcd(x, 2)\n", "math.gcd() of a float"),
        ("import math\ndef f(x: float) -> float:\n    return math.hypot(x, x, x)\n", "with 3 arguments"),
        ("import math\ndef f(x: float) -> float:\n    return math.pi(x)\n", "a constant, not a function"),
        ("import math\ndef f(x: float) -> float:\n    g = math.sqrt\n    return x\n", "only supported as a call"),
        ("import math\ndef f(s: str) -> float:\n    return math.sqrt(s)\n", "math.sqrt() of a str"),
    ],
)
def test_unsupported_math_is_refused(code: str, message: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match=re.escape(message)):
        convert(code)
