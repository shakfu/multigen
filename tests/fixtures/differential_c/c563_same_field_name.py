from collections import Counter, defaultdict, deque


class A:
    def __init__(self) -> None:
        self.counts: dict[str, int] = {}


class B:
    def __init__(self) -> None:
        self.counts: Counter[str] = Counter()
        self.q: deque[int] = deque()

    def add(self, k: str) -> None:
        self.counts[k] += 1


def main() -> None:
    a, b = A(), B()
    a.counts["x"] = 1
    b.add("y")
    for k, v in a.counts.items():
        print(k, v)
    for k, v in b.counts.items():
        print(k, v)
    print(a.counts, b.counts, a.counts.get("x"), b.counts["zz"])
    for k in b.counts:
        print(k)


main()
