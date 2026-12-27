"""C322: | & - ^ of sets, their in-place forms, comparisons, and the methods that take any iterable."""


class H:
    def __init__(self) -> None:
        self.s: set[int] = {1, 2}
        self.n = 0

    def more(self) -> set[int]:
        self.n += 1
        self.s = {100}
        return {self.n, 50}


def f(n: int) -> set[int]:
    print("f", n)
    return {n, n + 1}


def grow(s: set[int]) -> None:
    s |= {77}
    s -= {1}


def main() -> None:
    a = {1, 2, 3}
    b = {2, 3, 4}
    print(sorted(a | b), sorted(a & b), sorted(a - b), sorted(a ^ b), sorted(b - a))
    print(sorted(a | b | {9}), sorted((a - b) | (b - a)), len(a & b), 1 in a - b)
    c = a | b
    c.add(10)
    print(sorted(c), sorted(a))
    w = {"x", "y"}
    v = {"y", "z"}
    print(sorted(w | v), sorted(w & v), sorted(w - v), sorted(w ^ v), min(w | v))
    print(sorted(a.union(b)), sorted(a.union([7, 8], b)), sorted(a.union()), sorted(a.intersection([1, 9])))
    print(
        sorted(a.difference(b, {1})),
        sorted(a.symmetric_difference(b)),
        sorted(w.union("ab")),
        sorted(a.union(range(3))),
    )
    print(a.issubset({1, 2, 3, 4}), a.issuperset([1]), a.isdisjoint({9}), a.isdisjoint(b), w.isdisjoint(["y"]))
    print(a == b, a != b, a == {3, 2, 1}, a <= b, {2} < a, a < a, a <= a, a >= {1}, a > {1}, a > a)
    print(a == set(), a != set(), len(a | set()))
    if a & b:
        print("common")
    if not (a - a):
        print("none")
    s = {1, 2}
    t = s
    s |= {3}
    s |= s
    print(sorted(t))
    s &= {2, 3, 4}
    print(sorted(t))
    s ^= {3, 9}
    print(sorted(t))
    s -= {9}
    print(sorted(t))
    s -= s
    print(sorted(t), len(t))
    s ^= {4}
    s ^= s
    s.update([5, 6], {7})
    s.update(range(2))
    s.intersection_update({0, 5, 7})
    s.difference_update([5])
    s.symmetric_difference_update({7, 8})
    print(sorted(t))
    grow(t)
    print(sorted(s))
    h = H()
    h.s |= h.more()
    print(sorted(h.s))
    h.s -= {50}
    h.s.update({3})
    print(sorted(h.s), sorted(f(1) | f(2)), sorted(f(5) - f(6)), f(1) == f(1))
    n = 0
    for x in sorted(a | b):
        n += x
    print(n, sum(a | b), sorted([x * 2 for x in a & b]), {x for x in a - b} == {1})
    ws: set[str] = set()
    for q in ["a", "b", "a"]:
        ws |= {q + "!"}
    ws ^= {"a!", "c"}
    ws &= {"c", "b!"}
    print(sorted(ws))
    fl = {1.5, 2.5} | {0.5}
    print(len(fl), 0.5 in fl)
    d = {"k": 1, "x": 2}
    print(sorted(w - set(d)), sorted(w.intersection(d)), sorted(w.union(d.keys())))


if __name__ == "__main__":
    main()
