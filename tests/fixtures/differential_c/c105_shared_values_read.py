"""C105: names that share a list or an object translate when nothing resizes or mutates them."""


class Point:
    def __init__(self, x: int, y: int) -> None:
        self.x = x
        self.y = y

    def moved(self, dx: int) -> int:
        return self.x + dx


class Line:
    def __init__(self, a: Point, b: Point) -> None:
        self.a = a
        self.b = b

    def length2(self) -> int:
        return (self.a.x - self.b.x) ** 2 + (self.a.y - self.b.y) ** 2


def build(n: int) -> list[list[int]]:
    grid: list[list[int]] = []
    for i in range(n):
        row: list[int] = []
        for j in range(n):
            row.append(i * j)
        grid.append(row)
    return grid


def total(grid: list[list[int]]) -> int:
    t: int = 0
    for row in grid:
        for v in row:
            t += v
    return t


def zero_diag(grid: list[list[int]]) -> None:
    i: int = 0
    for row in grid:
        row[i] = 0
        i += 1


def main() -> int:
    g: list[list[int]] = build(4)
    print(total(g))
    zero_diag(g)
    print(total(g), g[3][3], g[3][2])
    r: list[int] = g[2]
    print(len(r), r[3])
    p: Point = Point(1, 2)
    q: Point = Point(4, 6)
    ln: Line = Line(p, q)
    print(ln.length2(), p.moved(3))
    xs: list[int] = [3, 1, 2]
    ys: list[int] = xs
    print(len(ys), ys[0])
    return 0


if __name__ == "__main__":
    main()
