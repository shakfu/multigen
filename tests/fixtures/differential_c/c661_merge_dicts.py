"""C661: `|` and `|=` of dicts keep Python's order and share the values."""

from typing import Optional


class P:
    def __init__(self) -> None:
        self.opts: dict[str, int] = {"a": 1}
        self.names: dict[str, str] = {}


def merged(a: dict[str, int], b: dict[str, int]) -> dict[str, int]:
    return a | b


def f(s: str) -> dict[str, int]:
    print("f", s)
    return {s: len(s)}


a = {"x": 1, "y": 2}
b = {"y": 3, "z": 4}
print(a | b, b | a, a, b)
print(merged(a, b), len(a | b), "z" in (a | b), (a | b)["y"])
c = f("one") | f("three") | a
print(c)
a |= b
print(a)
a |= a
a |= {}
a |= f("two")
print(a, a | {})
p = P()
q = p.opts
p.opts |= {"b": 2}
p.opts |= f("q")
print(q, q is p.opts)
p.names |= {"k": "v"}
p.names |= {"k": "w" * 2}
print(p.names)
lists = {1: [1], 2: [2]}
more = lists | {2: [5], 3: [6]}
more[1].append(9)
print(lists, more)
nested = {"a": {"x": 1}}
nested["a"] |= {"y": 2}
print(nested)
o: dict[str, Optional[int]] = {"a": None}
o = o | {"b": 3}
print(o)
for k, v in (a | b).items():
    print(k, v)
print(sorted(a | b), sum((a | b).values()))
defaults = {"host": "local", "port": "80"}
given = {"port": "81"}
config = defaults | given
print(config["host"] + ":" + config["port"])
