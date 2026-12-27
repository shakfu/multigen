"""C300: loops and comprehensions over enumerate() and zip()."""


def case_loops() -> None:
    a, b = (1, 1)
    for _ in range(10):
        a, b = (b, a + b)
    print(a, b)
    xs = [5, 3, 9]
    ys = ["a", "b"]
    for i, x in enumerate(xs, 1):
        print(i, x)
    for x, y in zip(xs, ys):
        print(x, y)
    for i, (x, y) in enumerate(zip(xs, ys)):
        print(i, x, y)
    for i, c in enumerate("hey"):
        print(i, c)
    print([i * x for i, x in enumerate(xs)], [x for x, y in zip(xs, ys) if y == "b"])
    print({y: x for x, y in zip(xs, ys)}, sum((x * z for x, z in zip(xs, xs))))
    xs[0], xs[2] = (xs[2], xs[0])
    print(xs)
    for t in (3, 4, 5):
        print(t)
    print(list(enumerate(ys)), list(zip(xs, ys)), [(x, y) for x, y in zip(ys, xs)])
    print(dict(zip(ys, xs)))
    i = j = k = 7
    print(i, j, k)
    grid = [(r, r * r) for r in range(3)]
    print(grid)


def case_contin() -> None:
    xs = [3, 4, 5, 6]
    for i, x in enumerate(xs):
        if x == 4:
            continue
        if i == 3:
            break
        print(i, x)
    else:
        print("no")
    for a, b in zip(xs, xs):
        if a == 4:
            continue
        print(a + b)
    for i, x in enumerate(xs):
        pass
    else:
        print("done", i, x)


def case_afterloop() -> None:
    i, x = (-1, -1)
    for i, x in enumerate([7, 8]):
        pass
    print(i, x)
    e: list[int] = []
    for i, x in enumerate(e, 5):
        print("never")
    print(i, x)


def case_ziplen() -> None:
    xs, ys, zs = ([1, 2, 3], ["a", "b"], [True, False, True])
    print([(x, y, z) for x, y, z in zip(xs, ys, zs)])
    print([x for x, y in zip(ys, xs) if y > 1])
    for x, y in zip("abc", range(10)):
        print(x, y)
    for n, m in zip(range(2, 5), xs):
        print(n, m)
    print({x: i for i, x in enumerate(ys)}, len(list(zip(xs, ys))))
    print(sum((i * x for i, x in enumerate(xs, 1))), max((x * i for i, x in enumerate(xs))))
    print(any((x == y for x, y in zip(xs, [0, 2]))), all((x < y for x, y in zip(xs, [2, 3]))))


def case_comp_nested() -> None:
    xs = [1, 2]
    ys = [[(i, j) for j in range(i)] for i in range(3)]
    print(ys)
    print([sum((a * b for a, b in zip(xs, [i, i]))) for i in range(3)])
    print([[k * v for k, v in enumerate(xs)] for _ in range(2)])


def case_matrix() -> None:
    grid: list[list[int]] = [[1, 2], [3, 4]]
    for r, row in enumerate(grid):
        for c, v in enumerate(row):
            print(r, c, v)
    print([sum((a * b for a, b in zip(row, [1, 1]))) for row in grid])
    moves = [(0, 1), (1, 0), (0, -1), (-1, 0)]
    x, y = (0, 0)
    for dx, dy in moves[:2]:
        x, y = (x + dx, y + dy)
    print(x, y, moves[1:3])
    for dx, dy in [(0, 1), (1, 0)]:
        print(dx, dy)


def f() -> list[int]:
    return [1, 2]


def case_forcall() -> None:
    for x in sorted([3, 1]):
        print(x)
    for x in f():
        print(x)
    for x in [i * 2 for i in range(3)]:
        print(x)


def main() -> None:
    case_loops()
    case_contin()
    case_afterloop()
    case_ziplen()
    case_comp_nested()
    case_matrix()
    case_forcall()


if __name__ == "__main__":
    main()
