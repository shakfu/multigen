"""C refuses a bool stored in a container, which would print 1 where Python prints True.

Probe c53 runs this end to end.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(body: str) -> str:
    return MultiGenPythonToCConverter().convert_code(f"def main() -> int:\n    {body}\n    return 0\n")


@pytest.mark.parametrize(
    "body",
    [
        "xs: list[bool] = [True]",
        "d: dict[str, bool] = {}",
        "d: dict[bool, int] = {}",
        "s: set[bool] = set()",
        "xs: list[list[bool]] = []",
        "xs: list[int] = []\n    xs.append(1 > 0)",
        "xs: list[int] = [1]\n    xs.insert(0, True)",
        "s: set[int] = set()\n    s.add(not False)",
        "xs: list[int] = [1, 2]\n    xs[0] = True",
        "d: dict[str, int] = {}\n    d['k'] = 2 > 1",
        "d = {}\n    d[1] = True",
        "xs = []\n    xs.append(True)",
        "xs: list[int] = [x > 1 for x in range(3)]",
        "d: dict[int, int] = {x: x > 1 for x in range(3)}",
    ],
)
def test_bool_in_container_is_refused(body: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match="containers of bool are not supported"):
        convert(body)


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
