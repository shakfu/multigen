"""C set loops: accepted only when the result does not depend on iteration order.

C does not reproduce CPython's set order. Differential fixtures c26 and c27 run the
accepted and refused cases end to end; these tests cover the classifier's cases.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError

TEMPLATE = """
def f() -> int:
    s: set[int] = {{40, 3, 17}}
    t: int = 1
    g: float = 0.0
    other: set[int] = set()
    for x in s:
        {body}
    return t
"""


@pytest.mark.parametrize(
    "body",
    [
        "t += x",
        "t -= x",
        "t = t * x",
        "t = x | t",
        "t ^= x % 3",
        "other.add(x + 1)",
        "if x > 10:\n            t += 1\n        else:\n            t -= 1",
        "pass",
    ],
)
def test_order_free_body_accepted(body: str) -> None:
    MultiGenPythonToCConverter().convert_code(TEMPLATE.format(body=body))


@pytest.mark.parametrize(
    "body",
    [
        "print(x)",
        "t = x",
        "t = x - t",
        "t = t // x",
        "t += 10 % x",
        "s.add(x + 1)",
        "g += 0.5",
        "t += len(other)",
        "if t > 3:\n            t += x",
        "break",
        "return x",
    ],
)
def test_order_dependent_body_refused(body: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match="Iterating over set 's' is only supported"):
        MultiGenPythonToCConverter().convert_code(TEMPLATE.format(body=body))


def test_loop_variable_read_after_loop_refused() -> None:
    code = """
def f() -> int:
    s: set[int] = {40, 3, 17}
    x: int = 0
    for x in s:
        pass
    return x
"""
    with pytest.raises(UnsupportedFeatureError, match="Iterating over set 's' is only supported"):
        MultiGenPythonToCConverter().convert_code(code)
