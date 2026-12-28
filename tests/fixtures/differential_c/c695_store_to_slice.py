def words() -> list[str]:
    print("words")
    return ["x", "y"]


def at(i: int) -> int:
    print("at", i)
    return i


class Item:
    def __init__(self, n: int) -> None:
        self.n: int = n


class Bag:
    def __init__(self) -> None:
        self.items: list[int] = [1, 2, 3]


def main() -> None:
    xs: list[int] = [1, 2, 3, 4, 5]
    xs[1:3] = [9]
    print(xs)
    xs[1:1] = [7, 8]
    print(xs)
    xs[:0] = xs
    print(xs)
    xs[2:4] = []
    print(xs)
    xs[len(xs) :] = [100, 101]
    print(xs)
    xs[5:2] = [55]
    print(xs)
    xs[-2:] = xs[:3]
    print(xs)
    xs[100:200] = [6]
    print(xs)
    xs[::2] = [0] * len(xs[::2])
    print(xs)
    xs[::-1] = list(range(len(xs)))
    print(xs)
    k: int = 1
    xs[0:2:k] = [1, 1, 1, 1]
    print(xs)
    xs[:] = [i * i for i in range(4)]
    print(xs)
    xs[1:2] = range(3)
    print(xs)
    xs[1:2] = (4, 5)
    print(xs)
    xs[1:2] = (i for i in range(2))
    print(xs)
    for step in [2, -1, 0]:
        try:
            xs[::step] = [1, 2]
        except ValueError as e:
            print(e)
    print(xs)
    ss: list[str] = ["a", "b", "c"]
    ss[1:2] = words()
    ss[at(0) : at(1)] = words()
    print(ss)
    ss[1:3] = ss
    print(ss)
    ss[::2] = [s + "!" for s in ss[::2]]
    print(ss)
    fs: list[float] = [1.0, 2.0]
    fs[:1] = [0.5, 0.25]
    print(fs)
    rows: list[list[int]] = [[1], [2], [3]]
    rows[0:2] = [[7, 8], []]
    rows[0][1:] = [3, 4]
    rows[1:1] = rows
    rows[0].append(5)
    print(rows)
    its: list[Item] = [Item(i) for i in range(4)]
    its[1:3] = [Item(9)]
    its[:1] = its[1:]
    print([t.n for t in its])
    b: Bag = Bag()
    b.items[1:2] = [5, 6]
    print(b.items)
    ts: list[tuple[int, str]] = [(1, "a"), (2, "b")]
    ts[:1] = [(3, "c"), (4, "d")]
    print(ts)
    bs: list[bool] = [True, False]
    bs[1:] = [True, True]
    print(bs)
    d: dict[str, list[int]] = {"k": [1, 2]}
    d["k"][:1] = [4, 4]
    print(d)
    xs[1:3] = [5]
    xs[1:2] = {7: 1, 8: 2}
    print(xs)
    xs[0:1] = sorted(xs, reverse=True)
    xs[0 : len(xs)] = [xs.pop(), xs.pop()]
    print(xs)
    none: list[int | None] = [1, None]
    none[:1] = [None, 3]
    print(none)


if __name__ == "__main__":
    main()
