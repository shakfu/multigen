from collections import Counter, defaultdict, deque


def show(q: deque[int]) -> None:
    for x in q:
        print(x, end=" ")
    print()


def total(d: dict[str, int]) -> int:
    return sum(d.values())


def build() -> dict[str, int]:
    d: dict[str, int] = defaultdict(int)
    d["a"] += 1
    return d


def hist(xs: list[int]) -> list[tuple[int, int]]:
    return Counter(xs).most_common()


class Lru:
    def __init__(self, cap: int) -> None:
        self.cap = cap
        self.order: deque[str] = deque()
        self.data: dict[str, int] = {}

    def get(self, k: str) -> int:
        if k not in self.data:
            return -1
        self.order.remove(k)
        self.order.append(k)
        return self.data[k]

    def put(self, k: str, v: int) -> None:
        if k in self.data:
            self.order.remove(k)
        elif len(self.order) == self.cap:
            del self.data[self.order.popleft()]
        self.order.append(k)
        self.data[k] = v


def main() -> None:
    q = deque([1, 2])
    q2 = deque(q)
    q2.extend(q)
    q2 += q
    q += [5]
    show(q2)
    show(q)
    print(Counter(q2), Counter(q) + Counter([5, 5]))
    print(build(), total(build()))
    c = Counter("aab")
    c2 = Counter(c)
    c2["a"] = 0
    c3 = dict(c)
    print(c, c2, c3, hist([3, 3, 1]))
    lru = Lru(2)
    lru.put("a", 1)
    lru.put("b", 2)
    print(lru.get("a"))
    lru.put("c", 3)
    print(lru.get("b"), lru.get("a"), lru.get("c"), lru.order)
    d1 = defaultdict(list, {"k": [1]})
    d2 = d1.copy()
    d2["k"].append(2)
    d2["z"].append(3)
    print(d1, d2)


main()
