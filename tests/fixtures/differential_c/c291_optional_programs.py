"""C291: small programs that use None for a missing value."""

from dataclasses import dataclass, field


@dataclass
class Item:
    name: str
    price: float | None = field(default=None)
    parts: list[int] | None = field(default_factory=list)


class Box:
    def __init__(self) -> None:
        self.items: dict[str, Item] = {}

    def find(self, name: str) -> Item | None:
        return self.items.get(name)

    def price(self, name: str) -> float | None:
        item = self.find(name)
        if item is None:
            return None
        return item.price


def parse(text: str) -> int | None:
    try:
        return int(text)
    except ValueError:
        return None


def longest(ws: list[str]) -> str | None:
    best: str | None = None
    for w in ws:
        if best is None or len(w) > len(best):
            best = w
    return best


def fib(n: int, memo: dict[int, int] | None = None) -> int:
    if memo is None:
        memo = {}
    if n < 2:
        return n
    known = memo.get(n)
    if known is not None:
        return known
    memo[n] = fib(n - 1, memo) + fib(n - 2, memo)
    return memo[n]


def depth(n: int | None) -> int | None:
    if n is None:
        return None
    if n == 0:
        return 0
    below = depth(n - 1)
    return below + 1 if below is not None else None


def main() -> None:
    box: Box = Box()
    box.items["a"] = Item("a", 2.5)
    box.items["b"] = Item("b")
    names: list[str] = ["a", "b", "c"]
    for n in names:
        p = box.price(n)
        print(n, p, "n/a" if p is None else f"{p:.2f}")
    values = [parse(t) for t in "1 x 3 -4 q".split()]
    good = [v for v in values if v is not None]
    print(values, good, sum(good), max(good), sorted(good))
    print(longest([]), longest(["a", "ccc", "bb"]))
    print(fib(60), depth(5), depth(None))
    it = box.items["b"]
    ps = it.parts
    if ps is not None:
        ps.append(4)
    print(it.parts, box.items["a"].parts)
    first: int | None = None
    second: int | None = None
    for v in good:
        if first is None or v > first:
            second = first
            first = v
        elif second is None or v > second:
            second = v
    print(first, second)
    count = 0
    for i in range(20000):
        t = parse(str(i % 7))
        if t is not None and t > 3:
            count += t
    print(count)


if __name__ == "__main__":
    main()
