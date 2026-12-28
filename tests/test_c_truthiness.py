"""C lowering of truth tests, value-returning and/or, conditional expressions and concatenation.

Fixtures c71, c72 and c75 check behaviour against CPython; these tests pin the refusals.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


def test_instance_is_true_unless_its_class_decides() -> None:
    use = "\n\ndef f(p: P) -> int:\n    return 1 if p else 0\n"
    plain = "class P:\n    def __init__(self) -> None:\n        self.v: int = 0\n"
    data = "from dataclasses import dataclass\n\n\n@dataclass\nclass P:\n    v: int\n"
    assert "((p) != NULL)" in convert(plain + use)
    for source in (plain, data):
        for method, result in (("__bool__(self) -> bool", "False"), ("__len__(self) -> int", "0")):
            c_code = convert(f"{source}\n    def {method}:\n        return {result}\n{use}")
            assert f"P_{method.partition('(')[0]}((P*)__mgen_tested)" in c_code


def test_str_condition_tests_the_first_byte() -> None:
    c_code = convert("def f(s: str) -> int:\n    if s:\n        return 1\n    return 0\n")
    assert "if (((s)[0] != '\\0'))" in c_code


@pytest.mark.parametrize(
    "body,message",
    [
        ("    return 1 if n else 2.5\n", "may yield double or int"),
        ("    x: float = n or 1.5\n    return 0\n", "may yield double or int"),
        ('    s: str = "a"\n    s -= 2\n    return 0\n', r"s -= 2 is not supported on a char\*"),
        ("    xs: list[int] = [1]\n    xs -= [1]\n    return 0\n", r"xs -= \[1\] is not supported on a vec_int"),
        ("    xs: list[int] = [1]\n    xs *= 1.5\n    return 0\n", "repeated an int number of times"),
        ("    xs: list[int] = [1]\n    ys: list[int] = xs * 1.5\n    return 0\n", r"xs \* 1.5 is not supported"),
        ("    xs: list[int] = [1]\n    fs: list[float] = [1.5]\n    xs += fs\n    return 0\n", "Extending a vec_int"),
        ('    print(n, file="x")\n    return 0\n', r"print\(file=...\) is not supported"),
    ],
)
def test_refusals(body: str, message: str) -> None:
    code = "class P:\n    def __init__(self) -> None:\n        self.v = 1\n\ndef f(n: int) -> int:\n" + body
    with pytest.raises(UnsupportedFeatureError, match=message):
        convert(code)
