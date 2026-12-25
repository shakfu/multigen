"""C215: a list literal may mix a name and an expression of one type.

The validator compared node kinds, so `[n, n + 1]` was refused.
"""


def part1() -> int:
    y: float = 1.5
    xs = [y, y * 2]
    n: int = 1
    ys = [n, n + 1]
    print(xs, ys)
    b = [n > 1, True]
    print(b)
    return 0


def part2() -> int:
    m: list[list[float]] = [[1.5]]
    m[0][0] = 2.5
    xs: list[int] = [2, 3]
    print(m, 2.5 in xs, 2.0 in xs)
    n: int = 4
    ys: list[int] = [n, n + 1, 7]
    print(ys)
    for y in ys[1:]:
        print(y)
    return 0


def main() -> int:
    part1()
    part2()
    return 0


if __name__ == "__main__":
    main()
