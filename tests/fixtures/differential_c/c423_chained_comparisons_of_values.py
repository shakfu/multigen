"""Chained comparisons of enum members, lists, sets, dict values and None, at module level."""

import sys
from enum import Enum, IntEnum


class Level(IntEnum):
    LOW = 1
    MID = 2
    TOP = 3


class Color(Enum):
    RED = "r"
    BLUE = "b"


def pick(n: int) -> Level:
    print("pick", n)
    return Level(n)


def text(n: int) -> str:
    return "ab" * n


def maybe(n: int) -> "int | None":
    return n if n > 0 else None


def lst(n: int) -> list[int]:
    print("lst", n)
    return [n, n + 1]


k = 4
print(0 < k < 9, Level.LOW < Level.MID < Level.TOP, 0 < pick(2) < 3, Level.LOW < pick(2) <= Level.MID)
print(Color.RED == Color.RED == Color.BLUE, Color.RED is Color.RED is Color.RED)
print("a" < text(2) < "b", text(1) == text(1) == "ab", "b" in text(1) in ["ab"])
d = {"a": 1, "b": 5}
print(0 < d["a"] < d["b"] < 6, 0 < d.get("b", 0) < 3)
print(1 in lst(1) == [1, 2], 5 in lst(1) == lst(3), lst(1) == lst(1) == lst(1))
m = maybe(3)
if m is not None and 0 < m < 5:
    print("m")
xs = [3, 1, 2]
print(sorted(xs, key=lambda v: 1 < v < 3), min(xs) < max(xs) < 9)
print(all(0 < v < 4 for v in xs), any(1 < v * v < 5 for v in xs))
print({v: 1 < v + 1 < 4 for v in xs})
s = {1, 2}
print(1 in s == {1, 2}, 0 < len(s) < 3, s < {1, 2, 3} < {1, 2, 3, 4})
print(0.5 < k < 4.5, 3 < k * 1.0 < 5, True == (k == 4) == True)
if 3 < k < 5:
    sys.exit(3)
