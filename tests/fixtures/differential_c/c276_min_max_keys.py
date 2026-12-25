"""C276: min() and max() with key=: the first of equal keys wins, for elements of every type."""


class Item:
    def __init__(self, name: str, price: float) -> None:
        self.name: str = name
        self.price: float = price

    def cost(self, tax: float) -> float:
        return self.price * tax


def loud(n: int) -> int:
    print("key", n)
    return n % 3


def longest(words: list[str]) -> str:
    return max(words, key=len)


def cheapest(items: list[Item]) -> Item:
    return min(items, key=lambda i: i.price)


def make(n: int) -> list[Item]:
    return [Item("made " + str(i), float(i % 3)) for i in range(n)]


def drop(items: list[Item]) -> int:
    items.clear()
    return 1


def main() -> int:
    words: list[str] = ["pear", "Fig", "apple", "kiwi", "grape", "Dog"]
    print(max(words, key=len), min(words, key=len), min(words, key=str.lower), longest(words) + "!")
    print(max(words, key=lambda w: w[-1]).upper(), len(min(words, key=lambda w: w[1:])), min(words, key=len) == "Fig")
    ns: list[int] = [5, 3, 4, 1, 8]
    print(min(ns, key=loud), max(ns, key=lambda n: n % 4) + 1, max(ns, key=lambda n: n > 3), max(ns, key=None))
    fs: list[float] = [1.5, -2.5, 2.5]
    print(max(fs, key=abs), min(fs, key=lambda f: f * f), max(fs, key=lambda f: str(f)))
    counts: dict[str, int] = {"a": 3, "b": 7, "c": 7}
    print(
        max(counts, key=counts.get), min(counts, key=lambda k: counts[k]), sorted(counts, key=counts.get, reverse=True)
    )
    print(max(counts.values(), key=lambda v: -v), max(3, -9, 4, key=abs), min("bb", "a", "cc", key=len))
    items: list[Item] = [Item("x", 2.5), Item("y", 1.5), Item("z", 2.5), Item("w", 1.5)]
    tax: float = 1.1
    best: Item = max(items, key=lambda i: i.cost(tax))
    best.name = best.name + "?"
    print(items[0].name, cheapest(items).name, max(make(5), key=lambda i: i.price).name)
    print(max(items, key=lambda i: i.name).price + drop(items), len(items))
    rows: list[list[int]] = [[3, 1], [2], [1, 5, 6]]
    row: list[int] = max(rows, key=len)
    row.append(9)
    print(rows, min(rows, key=lambda r: r[0]), len(min(rows, key=len)), sum(max(rows, key=sum)))
    print(
        max("hello", key=ord), min((n * 7 % 10 for n in ns), key=lambda n: -n), max([n for n in ns if n > 2], key=str)
    )
    none: list[str] = []
    try:
        print(max(none, key=len))
    except ValueError:
        print("empty")
    try:
        print(min(ns, key=lambda n: 1 // (n - 4)))
    except ZeroDivisionError:
        print("raised")
    total: int = 0
    for k in range(300):
        total += len(max(words, key=lambda w: w[k % 3 :])) + min(make(4), key=lambda i: -i.price).name.count("2")
    print(total)
    return 0


if __name__ == "__main__":
    main()
