"""C83: list operations: append, pop, len, in, sum/max/min, nested lists, float and str lists, sorted."""


def main() -> int:
    xs: list[int] = [5, 3, 8, 1]
    xs.append(7)
    print(len(xs), xs[0], xs[len(xs) - 1], xs.pop(), len(xs))
    print(xs[0], xs[1], xs[len(xs) - 1])
    print(xs[0], 8 in xs, 42 in xs, sum(xs), max(xs), min(xs))

    xs += [10, 11]
    print(len(xs), xs[len(xs) - 1])
    grid: list[list[int]] = []
    for i in range(3):
        row: list[int] = []
        for j in range(3):
            row.append(i * j)
        grid.append(row)
    print(grid[2][2], len(grid), len(grid[0]))
    grid[1][1] = 42
    print(grid[1][1])
    fs: list[float] = [1.5, 2.5]
    fs.append(3.0)
    print(sum(fs), max(fs), fs[2])
    ss: list[str] = ["b", "a", "c"]
    print(ss[0], ss[2], "a" in ss, len(ss))
    s2: list[int] = sorted(xs)
    print(s2[0], xs[0])

    print(len(xs))
    return 0


if __name__ == "__main__":
    main()
