"""C262: sorted(), sum(), min() and max() of a dict, a set or a str, without a comprehension."""


class Bag:
    def __init__(self) -> None:
        self.items: set[int] = {5, 9, 2}
        self.names: dict[str, int] = {"b": 1, "a": 2}


def table() -> dict[int, str]:
    t: dict[int, str] = {4: "x", 2: "y"}
    return t


def main() -> int:
    s: set[int] = {33, 1, 18}
    w: set[str] = {"pear", "fig"}
    d: dict[str, int] = {"z": 1, "y": 5}
    b: Bag = Bag()
    print(sorted(s), sum(s), min(s), max(s), sorted(s, reverse=True), sorted(w), sorted(d))
    print(sorted("banana"), sorted(b.items), sorted(b.names), sum(b.items), sum(table()), sorted(table()))
    for k in sorted(d):
        print(k, d[k])
    for c in sorted("hello"):
        print(c, end="")
    print()
    order: list[str] = sorted(d, reverse=True)
    print(order, len(sorted(s)), sorted(d.values()), [x + 1 for x in sorted(s)])
    empty: set[int] = set()
    print(sum(empty), sorted(empty))
    try:
        print(min(empty))
    except ValueError:
        print("empty")
    return 0


if __name__ == "__main__":
    main()
