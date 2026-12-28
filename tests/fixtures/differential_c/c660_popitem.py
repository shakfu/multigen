"""C660: d.popitem() of each kind of dict, kept, unpacked, and of an empty dict."""

from collections import Counter, defaultdict
from typing import Optional


class Node:
    def __init__(self, n: int) -> None:
        self.n = n


class Bag:
    def __init__(self) -> None:
        self.items: dict[str, Node] = {}

    def take(self) -> tuple[str, Node]:
        return self.items.popitem()


def drain(d: dict[str, int]) -> list[str]:
    out: list[str] = []
    while d:
        k, v = d.popitem()
        out.append(k * v)
    return out


def last(d: dict[int, list[int]]) -> tuple[int, list[int]]:
    pair = d.popitem()
    return pair


print(drain({"a": 1, "b": 2, "c": 3}))
b = Bag()
for i in range(3):
    b.items["n" + str(i)] = Node(i)
name, node = b.take()
print(name, node.n, len(b.items))
b.items.popitem()
print(list(b.items))
g = {1: [1, 2], 5: [3]}
k, xs = last(g)
xs.append(k)
print(k, xs, g)
print(g.popitem())
try:
    g.popitem()
except KeyError as e:
    print("empty", e)
try:
    print(g.popitem())
except KeyError as e:
    print("empty", e)
t = {(1, "a"): 2.5, (2, "b"): 3.5}
key, val = t.popitem()
print(key, val, t)
table = {"x": {"p": 1, "q": 2}}
print(table["x"].popitem(), table)
print({"z" + str(k): v for k, v in [table["x"].popitem()]}, table)
c = Counter("abca")
print(c.popitem(), c)
dd: defaultdict[str, list[int]] = defaultdict(list)
dd["a"].append(1)
dd["b"].append(2)
w, ws = dd.popitem()
print(w, ws, dict(dd))
o: dict[str, Optional[int]] = {"a": None, "b": 3}
print(o.popitem(), o.popitem(), o)
d = {"k1": "v1", "k2": "v2"}
s, r = d.popitem()
d["k3"] = s + r
print(d, s, r)
d.popitem()
d["k2"] = "again"
print(d, "k2" in d, d["k1"])
