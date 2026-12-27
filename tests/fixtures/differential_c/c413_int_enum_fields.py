"""C413: IntEnum in fields, defaults, properties, None and sort keys."""

from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum, IntEnum


class Level(IntEnum):
    LOW = 0
    MID = 1
    TOP = 2

    @property
    def next(self) -> int:
        return self + 1

    def above(self, other: Level) -> bool:
        return self > other

    @classmethod
    def parse(cls, s: str) -> Level:
        for m in cls:
            if m.name == s.upper():
                return m
        raise ValueError("no level " + s)


class Kind(str, Enum):
    A = "a"
    B = "b"

    def __str__(self) -> str:
        return self.value


DEFAULT = Level.MID
NAMES: dict[Level, str] = {Level.LOW: "low", Level.MID: "mid", Level.TOP: "top"}
SCALE = [Level.LOW * 2, Level.TOP * 2]


@dataclass
class Item:
    level: Level = Level.LOW
    kind: Kind = Kind.A
    seen: list[Level] = field(default_factory=list)
    score: int = 0


class Log:
    threshold: Level = Level.MID

    def __init__(self, level: Level = Level.LOW, prefix: str = "") -> None:
        self.level = level
        self.prefix = prefix
        self.lines: list[str] = []

    def write(self, level: int, text: str) -> None:
        if level >= self.level and level >= Log.threshold:
            self.lines.append(f"{level}:{self.prefix}{text}")

    def test(self, kind: str) -> bool:
        return kind == "a" and len(kind) == 1


def eq(a: Level | None, b: int) -> str:
    out = ""
    if a == b:
        out += "eq "
    if a != b:
        out += "ne "
    if a:
        out += "true "
    if not a:
        out += "false "
    if a is not None and a > 0:
        out += "pos "
    if a in (Level.LOW, Level.TOP):
        out += "in "
    return out


def pick(n: int) -> Level | None:
    return Level(n) if 0 <= n and n < 3 else None


def main() -> None:
    log = Log(Level.MID)
    log.write(Level.LOW, "a")
    log.write(Level.TOP, "b")
    log.write(level=1, text="c")
    print(log.lines, log.test(Kind.A), log.test(Kind.B))
    for n in range(4):
        print(eq(pick(n), n), eq(pick(n), 2))
    items = [Item(), Item(Level.TOP, Kind.B, [Level.MID], 3), Item(level=Level.MID)]
    items[0].score += items[1].level
    items[0].level = Level.parse("top")
    print([str(i.kind) for i in items], [i.level for i in items], items[0].score, items[1].seen)
    print(NAMES[DEFAULT], SCALE, DEFAULT.next, DEFAULT.above(Level.LOW), NAMES)
    best = max(items, key=lambda i: (i.level, i.score))
    print(best.level, best.kind)
    try:
        Level(7)
    except ValueError as e:
        print(e)
    try:
        Level.parse("zz")
    except ValueError as e:
        print(e)
    groups: dict[str, int] = {"a": 0, "b": 0}
    for it in items:
        groups[it.kind.value] += it.level
        print(groups[it.kind], end=" ")
    print(groups)
    s: set[Level] = {Level.LOW}
    s.add(Level.TOP)
    s.discard(Level.LOW)
    print(len(s), Level.TOP in s, 2 in [int(v) for v in sorted(s)])
    grid = [[0] * len(Level) for _ in Level]
    grid[Level.MID][Level.TOP] = 9
    print(grid, "abc"[Level.TOP], "abc"[: Level.TOP])
    t = 1.5 * Level.TOP
    print(t, Level.TOP / 4, -Level.TOP, ~Level.MID, +Level.MID)


main()
