"""C439: match: enums, dicts, bools, int | None, str, float and NamedTuples."""

from enum import Enum, IntEnum
from typing import NamedTuple


class Color(Enum):
    RED = 1
    GREEN = 2
    BLUE = 3


class Level(IntEnum):
    LOW = 1
    HIGH = 2


def name(c: Color) -> str:
    match c:
        case Color.RED:
            return "red"
        case Color.GREEN | Color.BLUE:
            return "cold"


def level(l: Level) -> int:
    match l:
        case Level.LOW:
            return 10
        case Level.HIGH:
            return 20
    return 0


def config(d: dict[str, int]) -> str:
    match d:
        case {"x": x, "y": y}:
            return f"{x},{y}"
        case {"x": 0}:
            return "zero"
        case {"x": x}:
            return f"x {x}"
        case {}:
            return "other"


def nested(d: dict[str, list[int]]) -> int:
    match d:
        case {"a": [x, *_], "b": [y]}:
            return x * y
        case {"a": []}:
            return 0
    return -1


def flag(b: bool) -> str:
    match b:
        case True:
            return "yes"
        case False:
            return "no"


def opt(n: int | None) -> str:
    match n:
        case None:
            return "none"
        case 0:
            return "zero"
        case int() if n < 0:
            return "neg"
        case int(v):
            return f"int {v + 1}"


def word(s: str) -> int:
    match s:
        case "a" | "b":
            return 1
        case str(x) if x.startswith("z"):
            return len(x)
        case "":
            return 0
        case _:
            pass
    return -1


def num(x: float) -> str:
    match x:
        case 0.0:
            return "zero"
        case -1.5:
            return "neg"
        case float(y):
            return f"{y:.2f}"


print(name(Color.RED), name(Color.BLUE), level(Level.LOW), level(Level.HIGH))
print(config({"x": 1, "y": 2}), config({"x": 0}), config({"x": 5}), config({"q": 1}))
print(nested({"a": [3, 4], "b": [5]}), nested({"a": []}), nested({"b": [1]}))
print(flag(True), flag(False), opt(None), opt(0), opt(-4), opt(8))
print(word("a"), word("b"), word("zoo"), word(""), word("q"), num(0.0), num(-1.5), num(2.0))

from typing import NamedTuple


class P(NamedTuple):
    x: int
    y: int


def f(p: P) -> str:
    match p:
        case P(0, 0):
            return "o"
        case P(x, y=0):
            return f"x{x}"
        case P(x, y):
            return f"{x} {y}"


print(f(P(0, 0)), f(P(1, 0)), f(P(1, 2)))
