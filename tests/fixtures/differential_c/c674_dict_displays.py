"""C674: `{**a, "k": v}` and dict(a, k=v) of each kind of dict."""

from collections import Counter, defaultdict
from typing import Optional


class Conf:
    def __init__(self) -> None:
        self.base: dict[str, int] = {"a": 1}


def f(s: str) -> dict[str, int]:
    print("f", s)
    return {s: 1}


def g(n: int) -> int:
    print("g", n)
    return n


a = {"x": 1, "y": 2}
print({**a, "x": 5}, {"x": 5, **a}, {"q": 0, **a, "z": 3, **{"y": 9, "w": 1}})
print({**f("p"), "k": g(1), **f("q"), "p": g(2)})
b = {**a}
b["n"] = 1
print(a, b)
c = Conf()
m = {**c.base, "b": 2}
print(m, c.base)
cnt = Counter("aab")
print({**cnt, "z": 9}, {**cnt})
dd: defaultdict[str, list[int]] = defaultdict(list)
dd["k"].append(1)
e = {**dd, "j": [2]}
e["k"].append(5)
print(e, dict(dd))
print(dict(a, x=7, v=8), dict(x=1, y=2), dict(**a, u=1), dict(p="q"))
ints = {1: "a", **{2: "b"}, 3: "c"}
print(ints, {**ints, 4: "d"})
n: dict[str, Optional[int]] = {"none": None, "x": 1}
print({**n, "y": 2}, {"z": None, **n})
rows = [{"id": i, **a} for i in range(2)]
print(rows)
nested = {"r": {**a, "k": 1}, "s": {**b}}
print(nested)
if {**a} == a:
    print("same")
for k, v in {**a, "end": 0}.items():
    print(k, v)
