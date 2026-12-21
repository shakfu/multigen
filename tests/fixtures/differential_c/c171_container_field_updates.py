"""C171: += on a list field, dict counters, truthiness, pop, clear and set removal on fields."""


class Acc:
    def __init__(self) -> None:
        self.items: list[int] = []
        self.counts: dict[int, int] = {}
        self.names: dict[str, int] = {}
        self.seen: set[int] = set()
        self.rows: list[list[int]] = [[], []]

    def feed(self, x: int) -> None:
        more: list[int] = [x * 1, x + 1]
        self.items += more
        if x in self.counts:
            self.counts[x] = self.counts[x] + 1
        else:
            self.counts[x] = 1
        self.names["k" + str(x)] = x
        self.seen.add(x)
        self.rows[x % 2].append(x)


def main() -> int:
    a = Acc()
    print(len(a.names))
    if not a.items:
        print("empty")
    xs: list[int] = [3, 4, 3]
    for x in xs:
        a.feed(x)
    if a.items:
        print("full", a.items)
    print(a.counts, a.names, a.rows, len(a.seen), 3 in a.seen)
    print(a.items.pop(), min(a.items), max(a.items))
    a.seen.remove(3)
    a.seen.discard(9)
    print(len(a.seen), 3 in a.seen)
    a.items.clear()
    print(a.items, len(a.items))
    total = 0
    for k, v in a.counts.items():
        total += k * v
    for name in a.names:
        total += len(name)
    print(total, [v * 2 for v in a.items])
    return 0


if __name__ == "__main__":
    main()
