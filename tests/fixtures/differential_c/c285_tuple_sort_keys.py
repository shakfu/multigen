"""C285: tuples of int, float, bool and str as the key of sort(), sorted(), min() and max()."""


class Item:
    def __init__(self, name: str, price: float, stock: int) -> None:
        self.name: str = name
        self.price: float = price
        self.stock: int = stock


def rank(w: str) -> int:
    return sum([ord(c) for c in sorted(w, key=lambda c: (c > "m", c))])


def main() -> int:
    counts: dict[str, int] = {}
    for w in "the cat and the hat and the bat sat".split():
        counts[w] = counts.get(w, 0) + 1
    print(sorted(counts, key=lambda w: (-counts[w], w)))
    print(sorted(counts, key=lambda w: (-counts[w], w), reverse=True))
    print(sorted(counts, key=lambda w: (counts[w],)), sorted(counts, key=lambda w: (counts[w],), reverse=True))
    items: list[Item] = [Item("b", 1.5, 3), Item("a", 1.5, 3), Item("c", 0.5, 9), Item("a", 1.5, 1), Item("d", 2.5, 0)]
    items.sort(key=lambda i: (i.stock > 0, -i.price, i.name))
    print([i.name + str(i.stock) for i in items])
    best: Item = max(items, key=lambda i: (i.price, i.name, -i.stock))
    print(best.name, best.stock, min(items, key=lambda i: (i.price * 2, i.stock)).name)
    unique: set[str] = {"pear", "fig", "kiwi", "apple", "plum"}
    print(sorted(unique, key=lambda w: (len(w), w)), max(unique, key=lambda w: (len(w) % 4, w)))
    print(sorted(unique, key=lambda w: w), sorted(["b", "a"], key=lambda w: (rank(w), w)))
    rows: list[list[int]] = [[2, 1], [1, 9], [2, 0], [1, 3]]
    print(sorted(rows, key=lambda r: (r[0], -r[1])))
    grid: list[int] = list(range(20))
    grid.sort(key=lambda n: (n % 3, n % 2 == 0, -n))
    print(grid)
    try:
        grid.sort(key=lambda n: (n, 1 // (n - 7)))
    except ZeroDivisionError:
        print(len(grid), grid[0])
    none: list[str] = []
    print(sorted(none, key=lambda w: (len(w), w)))
    return 0


if __name__ == "__main__":
    main()
