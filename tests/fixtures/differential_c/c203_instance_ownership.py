"""C203: instances and lists of them are freed with their owner, and kept when shared."""

from dataclasses import dataclass


@dataclass
class Item:
    name: str
    qty: int


class Vec:
    def __init__(self, x: int, y: int) -> None:
        if x < 0:
            raise ValueError("negative")
        self.x: int = x
        self.y: int = y

    def add(self, other: "Vec") -> "Vec":
        return Vec(self.x + other.x, self.y + other.y)

    def me(self) -> "Vec":
        return self


class Stack:
    def __init__(self, label: str) -> None:
        self.label: str = label
        self.items: list[int] = []
        self.words: list[str] = []
        self.pos: Vec = Vec(1, 2)
        self.rows: list[list[int]] = []

    def push(self, n: int) -> None:
        self.items.append(n)
        self.words.append(f"{self.label}-{n}-aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
        self.rows.append([n, n])

    def reset(self) -> None:
        self.items = []

    def total(self) -> int:
        t: int = 0
        for v in self.items:
            t += v
        for row in self.rows:
            t += len(row)
        return t + self.pos.x


def make(n: int) -> list[Item]:
    out: list[Item] = []
    for i in range(n):
        it: Item = Item("i" + str(i), i)
        out.append(it)
    return out


def biggest(items: list[Item]) -> Item:
    best: Item = items[0]
    for it in items:
        if it.qty > best.qty:
            best = it
    return best


def main() -> None:
    v: Vec = Vec(0, 0)
    keep: list[Vec] = []
    for i in range(5):
        v = v.add(Vec(i, 1))
        s = Stack("s" + str(i))
        for j in range(i):
            s.push(j)
        if i % 2 == 0:
            s.reset()
        print(s.total(), s.label, s.words, len(s.rows))
        its = make(i + 1)
        b = biggest(its)
        print(b.name, len(its), its[0].name, Item("a", 1) == Item("a", i))
        try:
            w = Vec(1 - i, 2)
            keep.append(w)
            u = w.me()
            print(u.x)
        except ValueError:
            print("neg")
        print(Vec(i, i).add(v).x, len(make(3)))
    print(v.x, v.y, len(keep), keep[0].y)


if __name__ == "__main__":
    main()
