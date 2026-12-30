"""A bool may be stored only where a container is declared to hold bool: elsewhere C would print 1 for True.

Probes c53 and c216 run this end to end.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(body: str) -> str:
    return MultiGenPythonToCConverter().convert_code(f"def main() -> int:\n    {body}\n    return 0\n")


@pytest.mark.parametrize(
    "body",
    [
        "xs: list[int] = []\n    xs.append(1 > 0)",
        "xs: list[int] = [1]\n    xs.insert(0, True)",
        "s: set[int] = set()\n    s.add(not False)",
        "xs: list[int] = [1, 2]\n    xs[0] = True",
        "d: dict[str, int] = {}\n    d['k'] = 2 > 1",
        "xs = []\n    xs.append(1)\n    xs.append(True)",
    ],
)
def test_bool_in_a_container_of_int_is_refused(body: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match="is a bool where an int is declared"):
        convert(body)


def test_bool_key_is_refused() -> None:
    with pytest.raises(UnsupportedFeatureError, match=r"dict\[bool, int\] is not supported"):
        convert("d: dict[bool, int] = {}")


@pytest.mark.parametrize(
    "body",
    [
        "d = {}\n    d[1] = True",
        "xs = []\n    xs.append(True)",
        "xs: list[list[bool]] = []",
        "d: dict[str, bool] = {}",
        "s: set[bool] = set()",
        "xs: list[int] = [x > 1 for x in range(3)]",
    ],
)
def test_container_of_bool_is_accepted(body: str) -> None:
    assert "bool" in convert(body)


def test_bool_from_container_read_is_accepted() -> None:
    c_code = convert("xs: list[int] = [1, 2]\n    b: bool = xs[0] > 1\n    print(b, len([x for x in xs if x > 1]))")
    assert "bool b" in c_code


def test_class_method_named_add_takes_a_bool() -> None:
    c_code = MultiGenPythonToCConverter().convert_code("""
class Tally:
    def __init__(self) -> None:
        self.n: int = 0

    def add(self, flag: bool) -> None:
        if flag:
            self.n += 1


def main() -> int:
    t: Tally = Tally()
    t.add(3 > 2)
    return t.n
""")
    assert "Tally_add" in c_code
