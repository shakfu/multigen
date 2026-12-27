"""Chained comparisons: each operand runs once, left to right, and only while the tests hold."""

calls = 0


def f(name: str, n: int) -> int:
    print("run", name)
    return n


def step() -> int:
    global calls
    calls += 1
    return calls


class Box:
    def __init__(self, low: int, high: int) -> None:
        self.low = low
        self.high = high
        self.items: list[int] = [low, high]

    @property
    def width(self) -> int:
        return self.high - self.low

    def has(self, n: int) -> bool:
        return self.low <= n <= self.high


def grade(score: float) -> str:
    if 0 <= score < 50.5:
        return "low"
    elif 50.5 <= score <= 100:
        return "high"
    return "none"


def in_grid(x: int, y: int, grid: list[list[int]]) -> bool:
    return 0 <= y < len(grid) and 0 <= x < len(grid[y])


def limited(low: "int | None", n: int) -> bool:
    if low is None:
        return False
    return low < n < low + 10


def main() -> None:
    for x in [0, 1, 5, 6]:
        print(1 <= x <= 5, not 1 <= x <= 5, 1 < x < 6 < 9, x == x == 1)
    print(f("a", 1) < f("b", 2) < f("c", 3))
    print(f("a", 3) < f("b", 2) < f("c", 3))
    print(f("a", 1) < f("b", 2) > f("c", 2) != f("d", 2))
    print(0 < step() < 2, calls)
    print(calls < step() < 5 < step(), calls)
    print(step() == calls == step(), calls)
    print(calls <= calls < step(), calls)
    print(grade(-1.0), grade(3.0), grade(50.5), grade(200.0))
    box = Box(2, 7)
    print(box.has(2), box.has(8), 4 < box.width < 6, 1 < box.items[0] < box.items[-1])
    grid = [[1, 2], [3]]
    for y in range(-1, 3):
        print([x for x in range(-1, 3) if in_grid(x, y, grid)])
    print([x for x in range(-3, 9) if 0 <= x * 2 < 9])
    print(sum(1 for c in "aZ09_z" if "a" <= c <= "z"), "a" < "b".upper() + "c" < "d")
    names = ["ann", "bob"]
    print("a" in "ab" in ["ab", "c"], "ann" in names == ["ann", "bob"], "x" < "y" in names)
    print(limited(3, 5), limited(None, 5), limited(3, 13))
    print((0, 0) <= (1, 2) < (3, 0))
    n = 0
    while 0 <= n * n < 50:
        n += 3
    print(n)
    assert 0 < n < 10, "range"
    both = 1 < n < 3 or 5 < n < 100
    print(both, f"{0 < n < 3}")
    try:
        print(0 < n // (n - n) < 3)
    except ZeroDivisionError:
        print("zero")
    print("yes" if 0 < len(names) < 3 else "no", 5 > n > 1 == True)


if __name__ == "__main__":
    main()
