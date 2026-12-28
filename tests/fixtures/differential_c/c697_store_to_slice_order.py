from collections import defaultdict

cut: int = 0
rows: list[list[int]] = [[1, 2], [3, 4]]


class Log:
    def __init__(self) -> None:
        self.text: list[str] = ["a", "b"]

    def extend(self, more: str) -> list[str]:
        self.text[len(self.text) :] = [more]
        print("extend", more)
        return self.text


def values() -> list[int]:
    global cut
    cut += 1
    print("values")
    return [cut, cut]


def bound(i: int) -> int:
    print("bound", i)
    return i


def row(i: int) -> list[int]:
    print("row", i)
    return rows[i]


def swap() -> list[int]:
    global rows
    rows = [[0, 0, 0], [5]]
    return [9]


def grow(xs: list[int]) -> list[int]:
    xs.append(1)
    return xs


def main() -> None:
    xs: list[int] = [0, 1, 2, 3]
    xs[cut:] = values()
    print(xs)
    row(1)[bound(0) : bound(1)] = values()
    print(rows)
    row(0)[bound(-1) :: bound(-1)] = values()
    print(rows)
    rows[0][:1] = swap()
    print(rows)
    log: Log = Log()
    log.text[: bound(1)] = log.extend("c")
    print(log.text)
    xs[len(xs) :] = grow(xs)
    print(xs)
    xs[max(*xs) :] = [min(*values(), bound(3))]
    print(xs)
    held: defaultdict[str, list[int]] = defaultdict(list)
    held["a"][:] = [1, 2]
    held["a"][1:] = held["b"]
    print(dict(held))
    if (n := len(xs)) > 2:
        xs[: n - 1] = [n]
    print(xs)
    grid: list[list[str]] = [["a", "b"], ["c"]]
    grid[0][:] = grid[1]
    grid[1][0] = "z"
    grid[:] = [grid[1], grid[0], grid[1]]
    grid[0][:1] = ["shared"]
    print(grid)
    try:
        xs[bound(0) :: 2] = values()
        xs[::0] = [1]
    except ValueError as e:
        print(e, xs)


if __name__ == "__main__":
    main()
