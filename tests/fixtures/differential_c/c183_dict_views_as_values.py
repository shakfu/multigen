"""C183: keys() and values() as values, reductions over list expressions, sorted() of list[str]."""


class Shop:
    def __init__(self) -> None:
        self.stock: dict[str, int] = {"pear": 4, "apple": 15}


def evens(n: int) -> list[int]:
    return [i for i in range(n) if i % 2 == 0]


def main() -> None:
    counts: dict[str, int] = {"the": 3, "cat": 1, "and": 2}
    print(max(counts.values()), min(counts.values()), sum(counts.values()))
    print(sorted(counts.keys()))
    print(len(counts.keys()), len(counts.values()))
    ks: list[str] = sorted(counts.keys())
    print(ks)
    prices: dict[int, float] = {3: 1.5, 1: 0.25}
    print(sorted(prices.keys()), sum(prices.values()), max(prices.values()))
    vs: list[float] = sorted(prices.values())
    print(vs)
    shop: Shop = Shop()
    print(sorted(shop.stock.keys()), max(shop.stock.values()))
    words: list[str] = ["pear", "Apple", "apple", "zoo", "\u00e9t\u00e9", "b"]
    print(sorted(words))
    print(sum(evens(9)), max(evens(9)), sorted(evens(5)))
    empty: dict[str, int] = {}
    print(sorted(empty.keys()), sum(empty.values()))
    try:
        print(max(empty.values()))
    except ValueError:
        print("empty max")


if __name__ == "__main__":
    main()
