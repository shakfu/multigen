"""C407: members of an IntEnum are ints that keep their name and repr."""

from enum import IntEnum


class Level(IntEnum):
    LOW = 1
    MID = 5
    HIGH = 10


def label(n: int) -> str:
    if n >= Level.HIGH:
        return "high"
    return f"n={n}" + str(n * 2)


def bump(level: Level, by: int) -> int:
    return level + by


def main() -> None:
    x = Level.LOW
    print(x, x.name, x.value, x + 1, x * 2, -x, x / 2)
    print(Level.LOW < Level.HIGH, x == 1, 1 == x, x != 5, x > 3, x == Level.LOW, x is Level.LOW)
    print([Level.LOW, Level.MID], f"{x} {x:03d}")
    print(label(Level.HIGH), label(Level.LOW), bump(Level.MID, 3))
    y = Level.HIGH + x
    print(y, y - Level.MID)
    levels = [Level.HIGH, Level.LOW, Level.MID]
    print(sorted(levels), max(levels), min(levels), sum(levels))
    levels.sort()
    print(levels, max(Level.LOW, Level.MID))
    levels.sort(reverse=True)
    print(levels, sorted(levels, key=lambda v: -v))
    print(Level(5), Level["MID"], list(Level), len(Level), sum(Level))
    xs = [10, 20, 30, 40, 50, 60]
    print(xs[x], xs[Level.LOW : Level.MID], x in [1, 2], 5 in xs)
    total = 0
    for level in Level:
        total += level
        for i in range(level):
            total += i
    print(total, int(x), float(x), abs(x), bool(x))
    counts: dict[Level, int] = {}
    for level in levels:
        counts[level] = counts.get(level, 0) + level
    print(counts)
    if x and not x == 2:
        print("yes")
    d = {1: "one", 5: "five"}
    print(d[Level.LOW], d.get(Level.MID, "?"), Level.LOW in d)
    print(any(levels), all(levels))


if __name__ == "__main__":
    main()
