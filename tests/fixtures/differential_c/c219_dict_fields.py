"""C219: a class field may be a dict of lists, a dict of str or a list of bool."""


class Box:
    def __init__(self) -> None:
        self.items: dict[str, list[int]] = {}
        self.names: dict[int, str] = {}
        self.on: list[bool] = [False, True]

    def add(self, k: str, v: int) -> None:
        if k not in self.items:
            self.items[k] = []
        self.items[k].append(v)
        self.names[v] = k
        self.on[0] = not self.on[0]

    def total(self) -> int:
        t: int = 0
        for v in self.items.values():
            t += sum(v)
        for n in self.names.values():
            t += len(n)
        return t


def fill(d: dict[str, list[int]]) -> None:
    d["f"] = [1, 2]
    d["f"].append(3)


def grow(d: dict[int, list[int]]) -> None:
    d[99] = [1]
    d[7].append(3)


def make(n: int) -> dict[int, list[int]]:
    out: dict[int, list[int]] = {}
    for i in range(n):
        out[i] = [i, i + 1]
    return out


def main() -> int:
    b: Box = Box()
    b.add("k", 1)
    b.add("k", 2)
    print(b.items, b.total(), make(3))
    fill(b.items)
    print(b.items["f"])
    c: dict[int, list[int]] = make(2)
    c[7] = [1]
    grow(c)
    print(c)
    return 0


if __name__ == "__main__":
    main()
