"""C169: list, dict and set fields: methods, indexing, iteration, membership, len and print."""


class Bag:
    def __init__(self, name: str) -> None:
        self.name = name
        self.items: list[int] = []
        self.counts: dict[str, int] = {}
        self.tags: set[int] = set()
        self.weights: dict[int, float] = {}

    def add(self, x: int, tag: str) -> None:
        self.items.append(x)
        self.counts[tag] = self.counts.get(tag, 0) + 1
        self.tags.add(x % 3)
        self.weights[x] = x * 0.5

    def total(self) -> int:
        t = 0
        for x in self.items:
            t += x
        return t

    def first(self) -> int:
        return self.items[0]


def main() -> int:
    b: Bag = Bag("b")
    b.add(4, "a")
    b.add(5, "a")
    b.add(9, "c")
    print(b.total(), b.first(), len(b.items), b.items[2], 5 in b.items)
    print(b.counts["a"], len(b.counts), len(b.tags), b.weights[9])
    print(b.items, b.counts)
    b.items[0] = 40
    b.items.append(1)
    print(b.items, b.total())
    return 0


if __name__ == "__main__":
    main()
