"""C code whose meaning or validity differs between gcc and clang, checked without either compiler."""

import re

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter

PRELUDE = """
class Counter:
    def __init__(self) -> None:
        self.n: int = 0

    def bump(self) -> int:
        self.n += 1
        return self.n

"""


def _print_line(call: str) -> str:
    """Return the C line for `call` in a main() that has a Counter `c` and an int `x`."""
    code = MultiGenPythonToCConverter().convert_code(
        PRELUDE + f"def main() -> None:\n    c: Counter = Counter()\n    x: int = 1\n    {call}\n"
    )
    return next(line for line in code.splitlines() if "printf(" in line)


@pytest.mark.parametrize("call", ["print(c.bump(), c.bump())", "print(c.bump(), c.n)", "print(c.n, c.bump(), 'end')"])
def test_print_binds_arguments_in_order(call: str) -> None:
    """C leaves printf's argument order unspecified, so no argument may still be a call or a field read."""
    binds, printed = _print_line(call).split("printf(")
    reads = re.findall(r"= [^;]*(Counter_bump|(?<=[.>])n\b)[^;]*;", binds)
    assert reads == ["Counter_bump" if "bump" in arg else "n" for arg in re.findall(r"c\.\w+", call)]
    assert "Counter_bump" not in printed
    assert not re.search(r"[.>]n\b", printed)


@pytest.mark.parametrize("call", ["print(c.n, x)", "print(len('ab'), x)", "print('n', c.bump())"])
def test_print_without_order_dependence_stays_plain(call: str) -> None:
    """One varying argument, or none with side effects, needs no temporaries."""
    assert _print_line(call).strip().startswith("printf(")


def test_dict_get_of_instances_points_to_a_const_pointer() -> None:
    """Since version 14, gcc rejects `const P** = P**`; the pointer is const, not the instance."""
    code = MultiGenPythonToCConverter().convert_code(
        PRELUDE
        + "def f(a: dict[str, Counter], b: dict[int, Counter], n: int) -> int:\n"
        + "    return a.get(str(n), Counter()).n + b.get(n + 1, Counter()).n\n"
    )
    assert code.count("Counter* const* ") == 2
    assert "const Counter**" not in code
