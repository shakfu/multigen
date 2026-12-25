"""C261: sorted(), sum(), min(), max() and len() of a comprehension over a set do not depend on its order."""


def main() -> int:
    s: set[int] = {33, 1, 18, 7, -4}
    w: set[str] = {"pear", "fig", "apple"}
    f: set[float] = {2.5, 0.5}
    e: set[int] = set()
    table: list[int] = [3, 1, 2]
    small: set[int] = {0, 2}
    print(sorted(x * 2 for x in s), sorted([x for x in s if x > 1]), sorted([x % 3 for x in s], reverse=True))
    print(sum(x * x for x in s), min(x + 1 for x in s), max(x for x in s if x < 10), sum(x > 1 for x in s))
    print(len([x for x in s if x > 1]), len([x * 0.5 for x in s]), len([x for x in f]), len([v for v in w if "p" in v]))
    print(sorted(v.upper() for v in w), sorted(len(v) for v in w), sum(len(v) for v in w), sorted(x for x in e))
    print(sorted(table[i] for i in small), ",".join(sorted([v[0] for v in w])))
    for x in sorted(x + 1 for x in s):
        print(x, end=" ")
    print(any(v.startswith("f") for v in w), all(v.strip() == v for v in w))
    return 0


if __name__ == "__main__":
    main()
