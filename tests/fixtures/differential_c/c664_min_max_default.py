"""C664: default= of min and max, with key=, views, generators, sets and None."""

from typing import Optional


class P:
    def __init__(self, n: int) -> None:
        self.n = n
        self.scores: list[int] = []

    def best(self) -> int:
        return max(self.scores, default=self.n)


def d(k: int) -> int:
    print("default", k)
    return k


def longest(words: list[str]) -> str:
    return max(words, key=len, default="")


def biggest(xs: list[int]) -> Optional[int]:
    return max(xs, default=None)


def cheapest(prices: dict[str, float]) -> float:
    return min(prices.values(), default=float("inf"))


def total(rows: list[list[int]]) -> int:
    t = 0
    for row in rows:
        t += max((x for x in row if x > 2), default=0)
    return t


e: list[int] = []
xs = [3, 1, 4]
print(max(xs, default=0), max(e, default=0), min(e, default=-1), min(xs, default=-1))
print(max(xs, default=d(7)), max(e, default=d(8)))
print(max((x for x in xs if x > 10), default=99), min([x * 2 for x in xs], default=9))
print(longest([]) == "", longest(["a", "ccc", "bb"]))
print(biggest([]), biggest([1, 5]))
print(cheapest({}), cheapest({"a": 2.5, "b": 1.5}))
print(total([[1, 2], [3, 9], [5]]))
p = P(42)
print(p.best())
p.scores.append(3)
print(p.best())
print(max(range(0), default=5), max(range(4), default=5))
s = {5, 2}
print(max(s, default=0), min(s, default=0))
m = {"a": 1, "bb": 2}
print(max(m, default="none"), max(m, key=m.get, default="none"), max(m.keys(), default="x"))
print(max((v for v in m.values() if v > 5), default=0) + 1)
ps = [P(1), P(5), P(3)]
top: Optional[P] = max(ps, key=lambda q: q.n, default=None)
print(str(top.n) if top is not None else "nobody")
low: Optional[P] = min([q for q in ps if q.n > 9], key=lambda q: q.n, default=None)
print(low is None)
print(f"{max([len(w) for w in ['a', 'bbb']], default=0)}")
if max(xs, default=0) > 3 and min(e, default=0) == 0:
    print("yes")
print(max("hello", default="?"), max("", default="?"))
print(max([(1, "a"), (2, "b")], default=(0, "")))
rows = [[3], [], [1]]
print(sorted(rows, key=lambda v: max(v, default=2)))
print([max(r, default=0) for r in [[1, 2], [], [7]]])
