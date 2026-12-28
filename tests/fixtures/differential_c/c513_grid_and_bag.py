"""C513: subscripts by tuple and str, del, and iteration."""

from typing import Iterator


class Grid:
    def __init__(self, w: int, h: int) -> None:
        self.w = w
        self.cells: list[int] = [0] * (w * h)
        self.reads = 0

    def __getitem__(self, p: tuple[int, int]) -> int:
        self.reads += 1
        return self.cells[p[1] * self.w + p[0]]

    def __setitem__(self, p: tuple[int, int], v: int) -> None:
        print("set", p, v)
        self.cells[p[1] * self.w + p[0]] = v

    def __len__(self) -> int:
        return len(self.cells)

    def __contains__(self, v: int) -> bool:
        return v in self.cells


class Bag:
    def __init__(self) -> None:
        self.d: dict[str, int] = {}

    def __getitem__(self, k: str) -> int:
        if k not in self.d:
            return 0
        return self.d[k]

    def __setitem__(self, k: str, v: int) -> None:
        self.d[k] = v

    def __delitem__(self, k: str) -> None:
        print("del", k)
        del self.d[k]

    def __iter__(self) -> Iterator[str]:
        return iter(self.d)

    def __len__(self) -> int:
        return len(self.d)


def tr(s: str, n: int) -> int:
    print(s)
    return n


def tb(s: str, b: Bag) -> Bag:
    print(s)
    return b


def main() -> None:
    g = Grid(3, 2)
    g[1, 1] = 5
    g[0, 0] = g[1, 1] + 1
    g[1, 1] += 2
    p = (1, 1)
    print(g[p], g[0, 0], len(g), 7 in g, 9 not in g, g.reads)
    b = Bag()
    if not b:
        print("empty")
    b["x"] = 1
    b["x"] += 4
    b["y"] += 1
    print(b["x"], b["zz"], len(b))
    for k in b:
        print(k, b[k])
    print([k + "!" for k in b], sorted(b), "x" in b)
    tb("obj", b)["k"] = tr("value", 3)
    print(tb("o", b)["k"] + tr("v", 1))
    del b["x"]
    print(bool(b), len(b), list(b))
    while b:
        for k in list(b):
            del b[k]
    print(len(b) == 0, "none" if not b else "some")
    n = b["q"] if b else -1
    print(n)


if __name__ == "__main__":
    main()
