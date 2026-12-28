class Item:
    def __init__(self, n: int) -> None:
        self.n: int = n


class Bag:
    def __init__(self) -> None:
        self.items: list[Item] = [Item(1), Item(2)]
        self.names: list[str] = ["first name that is long enough", "second name that is long enough"]

    def reset(self) -> int:
        self.items[:] = [Item(5)]
        self.names[:] = ["other"]
        return 0


def show(it: Item, n: int) -> int:
    return it.n + n


def join(s: str, n: int) -> str:
    return s + str(n)


def main() -> None:
    ss: list[str] = ["a string that is long enough for the heap " + str(i) for i in range(3)]
    for s in ss:
        ss[:] = ["z"]
        print(s)
    for i, s in enumerate(["b string that is long enough for the heap"] + ss):
        ss[0:1] = [s]
        print(i, s)
    its: list[Item] = [Item(1), Item(2)]
    for it in its:
        its[:] = [Item(3)]
        print(it.n)
    b: Bag = Bag()
    print(show(b.items[0], b.reset()))
    b = Bag()
    print(join(b.names[0], b.reset()))
    b = Bag()
    for name in b.names:
        b.reset()
        print(name)
    b = Bag()
    for it in b.items:
        b.reset()
        print(it.n)
    b = Bag()
    old: str = b.names[0]
    kept: Item = b.items[1]
    b.names[0:2] = []
    b.items[0:2] = []
    print(old, kept.n, len(b.names))
    rows: list[list[str]] = [["row text that is long enough for the heap"], ["x"]]
    for row in rows:
        rows[:] = [["new"]]
        for cell in row:
            row[:] = []
            print(cell)
    print(rows)


if __name__ == "__main__":
    main()
