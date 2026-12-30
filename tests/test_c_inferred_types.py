"""Types that the C backend finds without an annotation, and those that it must not guess.

Fixtures c159, c389, c740 and c741 check the accepted forms against CPython.
"""

import ast

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.c.inferred_types import InferredTypes
from multigen.backends.errors import UnsupportedFeatureError


def _written(source: str) -> str:
    tree = ast.parse(source)
    InferredTypes(tree).write()
    return ast.unparse(tree)


@pytest.mark.parametrize(
    ("body", "expected"),
    [
        ("xs = []\n    xs.append(1)", "xs: list[int] = []"),
        ("xs = []\n    xs.append(1)\n    xs.append(2.5)", "xs = []"),
        ("xs = []\n    xs.append(True)\n    xs.append(1)", "xs = []"),
        ("xs = []\n    xs.append(1)\n    xs.append(unknown())", "xs = []"),
        ("xs = []\n    xs.append(1 if xs else None)", "xs = []"),
        ("xs = []\n    xs.append(True + True)", "xs: list[int] = []"),
        ("xs = []\n    xs.append(round(2.5, 1))", "xs: list[float] = []"),
        ("xs = []\n    print(xs)", "xs = []"),
        ("d = {}\n    d['a'] = d.get('a', 0) + 1", "d: dict[str, int] = {}"),
        ("d = {}\n    d['a'] = d.get('a', 0) + 0.5", "d: dict[str, float] = {}"),
        ("d = {}\n    d['a'] = 1\n    d[2] = 1", "d = {}"),
        ("d = {}\n    d['a'] = {}\n    d['a'][1] = 'x'", "d: dict[str, dict[int, str]] = {}"),
        ("x = None\n    x = 1", "x: int | None = None"),
        ("x = None\n    x = 1\n    x = 'a'", "x = None"),
        ("x = None\n    x = unknown()", "x = None"),
        ("x = None\n    for x in [1, 2]:\n        pass", "x: int | None = None"),
        ("x = 1\n    x = None", "x = 1"),
        ("a = b = None\n    a = 1\n    b = 'x'", "b: str | None = None"),
        ("d = {'a': 1}\n    x = d.get('a')", "x: int | None = d.get('a')"),
        ("x = other.get('a')", "x = other.get('a')"),
        ("xs = []\n    ys = [xs for xs in ([1], [2])]\n    xs.append(1)", "xs = []"),
    ],
)
def test_local_variables(body: str, expected: str) -> None:
    assert f"    {expected}\n" in _written(f"def f() -> None:\n    {body}\n") + "\n"


@pytest.mark.parametrize(
    ("calls", "expected"),
    [
        ("f({'a': 1})", "dict[str, int]"),
        ("f({'a': 1})\nf({'b': 2})", "dict[str, int]"),
        ("f({'a': 1})\nf({'b': 2.5})", "dict"),
        ("f(d={'a': [1]})", "dict[str, list[int]]"),
        ("f({'a': 1, 'b': 'x'})", "dict"),
        ("f([1])", "dict"),
        ("", "dict"),
    ],
)
def test_bare_parameters_take_the_type_of_every_call(calls: str, expected: str) -> None:
    assert f"def f(d: {expected}) -> None:" in _written(f"def f(d: dict) -> None:\n    print(d)\n\n\n{calls}\n")


def test_a_name_that_two_functions_bind_has_two_types() -> None:
    code = _written(
        "def f() -> None:\n    xs = []\n    xs.append(1)\n\n\ndef g() -> None:\n    xs = []\n    xs.append('a')\n"
    )
    assert "xs: list[int] = []" in code
    assert "xs: list[str] = []" in code


def test_annotations_of_the_program_stay() -> None:
    source = "def f(xs: list[float]) -> None:\n    x: float | None = None\n    x = 1\n    ys: list[float] = []\n    ys.append(1)"
    assert _written(source) == source


@pytest.mark.parametrize(
    "body",
    [
        "    xs = []\n    xs.append(1)\n    xs.append('a')\n    print(xs)\n",
        "    xs = []\n    xs.append(True)\n    xs.append(1)\n    print(xs)\n",
        "    d = {}\n    d['a'] = 1\n    d['b'] = 'x'\n    print(d)\n",
        "    x = None\n    x = 1\n    x = 2.5\n    print(x)\n",
    ],
)
def test_values_of_two_types_are_refused(body: str) -> None:
    with pytest.raises(UnsupportedFeatureError):
        MultiGenPythonToCConverter().convert_code(f"def main() -> None:\n{body}")
