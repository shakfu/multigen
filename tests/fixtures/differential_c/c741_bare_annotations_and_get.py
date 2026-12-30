"""A bare `list`, `dict` or `set` takes its types from the calls, and `d.get(k)` gives `V | None`."""

from typing import Dict, List

STOCK = {"nut": 3, "bolt": 0}


class Item:
    def __init__(self, name: str):
        self.name = name


def total(prices: dict, names: list) -> float:
    return sum(prices[n] for n in names if n in prices)


def outer(prices: dict) -> float:
    return total(prices, ["a", "b", "z"])


def names_of(items: list) -> list:
    return [i.name for i in items]


def rows(text: str) -> List[Dict]:
    made = []
    for line in text.split(";"):
        row = {}
        for part in line.split(","):
            row[part[0]] = int(part[1:])
        made.append(row)
    return made


def fill(target: list, count: int) -> None:
    for i in range(count):
        target.append(str(i))


def common(a: set, b: set) -> int:
    return len(a & b)


def show(counts: dict) -> None:
    print(counts)


def main() -> None:
    print(outer({"a": 1.5, "b": 2.25}))
    print(names_of([Item("x"), Item("y")]), rows("a1,b2;c3"))
    texts: list = []
    fill(texts, 3)
    print(texts, common({1, 2, 3}, {2, 3, 4}))
    show({"y": 2})
    for key in ("nut", "bolt", "gear"):
        count = STOCK.get(key)
        if count is None:
            print(key, "is unknown")
        elif count:
            print(key, count + 1)
        else:
            print(key, "is out", count)
    items = {"a": Item("first")}
    found = items.get("a")
    missing = items.get("b")
    print(found.name if found else "none", missing is None)
    lists = {"p": [1, 2]}
    held = lists.get("p")
    if held is not None:
        held.append(3)
    print(lists)


if __name__ == "__main__":
    main()
