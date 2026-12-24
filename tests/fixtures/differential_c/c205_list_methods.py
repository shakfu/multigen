"""C205: insert, extend, pop(i), remove, index, count, reverse, sort, ==, and del xs[i]."""


class Bag:
    def __init__(self) -> None:
        self.items: list[str] = []

    def add(self, item: str) -> None:
        self.items.append(item + "!")
        self.items.sort()

    def take(self) -> str:
        return self.items.pop(0)


def grow(xs: list[int], n: int) -> int:
    xs.append(n)
    return n


def rework(xs: list[int]) -> None:
    xs.sort(reverse=True)
    xs.insert(1, 7)
    del xs[-1]


def ints() -> None:
    xs: list[int] = [3, 1, 2, 1]
    xs.insert(-1, 9)
    xs.insert(99, 8)
    xs.insert(-99, 0)
    print(xs, xs.index(1), xs.count(1), xs.count(5))
    xs.remove(1)
    print(xs.pop(1), xs.pop(-2), xs)
    xs.insert(xs.pop(0), xs.pop())
    xs.extend(xs)
    xs.extend([5, 6])
    xs.reverse()
    print(xs, xs == [6, 5], xs != sorted(xs), xs[:0] == [])
    rework(xs)
    print(xs, sorted(xs, reverse=len(xs) > 2))
    # Arguments run in order, before the list changes.
    xs.insert(grow(xs, 0), grow(xs, 4))
    print(xs.pop(grow(xs, 1)), xs)
    del xs[0], xs[0]
    print(xs)


def floats() -> None:
    # Equal elements keep their order, in reverse too.
    fs: list[float] = [0.0, -0.0, 2.5, -1.5, -0.0, 0.0]
    fs.sort()
    print(fs, sorted(fs, reverse=True), fs.count(0.0), fs.index(2.5))
    fs.remove(-1.5)
    print(fs == [0.0, 0.0, 0.0, 0.0, 2.5])


def strings() -> None:
    names: list[str] = ["pear", "fig", "a name too long for the inline buffer", "fig"]
    names.insert(0, names[2])
    names.insert(-1, "k" + str(len(names)))
    names.remove(names[2])
    print(names, names.count("fig"), names.index("pear"))
    names.sort(reverse=True)
    first = names.pop(0)
    del names[0]
    names.extend(names)
    names.extend("x y".split())
    print(first, names.pop().upper() + names.pop(1), names)
    print("b a".split() == ["b", "a"], sorted("b c a".split()), names == ["fig"])


def nested() -> None:
    grid: list[list[int]] = [[3, 1], [2], [5, 4]]
    row = grid.pop(0)
    del grid[0]
    grid.insert(0, [9, 8, 7])
    grid[0].sort()
    grid[0].insert(1, 0)
    grid.reverse()
    print(row, grid)


def raises() -> None:
    xs: list[int] = [1, 2]
    try:
        xs.pop(5)
    except IndexError:
        print("pop")
    try:
        del xs[-3]
    except IndexError:
        print("del")
    try:
        xs.remove(9)
    except ValueError:
        print("remove")
    try:
        print(xs.index(9))
    except ValueError:
        print("index")
    names: list[str] = []
    try:
        names.pop()
    except IndexError:
        print("empty", xs, names)


def main() -> None:
    ints()
    floats()
    strings()
    nested()
    raises()
    bag = Bag()
    bag.add("z")
    bag.add("m")
    bag.add("a")
    # print() reads the field after take() has changed it.
    print(bag.items, bag.take(), bag.items)


if __name__ == "__main__":
    main()
