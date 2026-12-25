"""C269: sort(key=...) and sorted(..., key=...) with functions, builtins, str methods and lambdas."""


class Item:
    def __init__(self, name: str, price: float) -> None:
        self.name: str = name
        self.price: float = price

    def cost(self, tax: float) -> float:
        return self.price * tax


def last(w: str) -> str:
    return w[-1]


def loud(n: int) -> int:
    print("key", n)
    return n % 3


def main() -> int:
    words: list[str] = ["pear", "Fig", "apple", "kiwi", "Date"]
    print(sorted(words, key=len), sorted(words, key=len, reverse=True), sorted(words, key=str.lower))
    words.sort(key=last)
    print(words, sorted(words, key=None), sorted(words, key=lambda w: w[1:] + str(len(w))))
    ns: list[int] = [5, 3, 4, 1]
    ns.sort(key=loud, reverse=True)
    print(ns, sorted(ns, key=lambda n: -n), sorted(ns, key=lambda n: n > 3), sorted(ns, key=lambda n: 1 / n))
    order: dict[str, int] = {"a": 3, "b": 1, "c": 2}
    print(sorted(order, key=lambda k: order[k]), sorted(order.keys(), key=lambda k: -order[k]))
    items: list[Item] = [Item("x", 2.5), Item("y", 1.5), Item("z", 2.5)]
    tax: float = 1.1
    items.sort(key=lambda i: i.cost(tax))
    print([i.name for i in items], [i.name for i in sorted(items, key=lambda i: i.name, reverse=True)])
    rows: list[list[int]] = [[3, 1], [2], [1, 5, 6]]
    rows.sort(key=len)
    print(rows, sorted(rows, key=lambda r: r[0]))
    rows[0].append(8)
    index: list[int] = list(range(len(ns)))
    index.sort(key=lambda i: ns[i])
    print(rows, index, sorted("hello", key=lambda c: -ord(c)), sorted((n * 2 for n in ns), key=lambda n: n % 5))
    none: list[str] = []
    none.sort(key=len)
    count: int = 0
    for k in range(500):
        for w in sorted(words, key=lambda w: w + str(k)):
            count += len(w)
    print(none, count, sorted(words, key=lambda w: "".join(sorted(w)) + str(sum(ord(c) for c in w))))
    return 0


if __name__ == "__main__":
    main()
