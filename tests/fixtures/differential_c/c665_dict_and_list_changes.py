"""C665: dict and list changes in functions, try bodies, globals and without annotations."""

from collections import defaultdict
from typing import Callable, Optional

STATE = {"a": 1}
LOG: list[str] = ["x"]


def merge_all(ds: list[dict[str, int]]) -> dict[str, int]:
    out: dict[str, int] = {}
    for d in ds:
        out |= d
    return out


def longest_run(xs: list[int]) -> int:
    runs: list[int] = []
    n = 0
    for x in xs:
        if x:
            n += 1
        else:
            runs.append(n)
            n = 0
    return max(runs, default=n)


def trim(xs: list[str], n: int) -> None:
    del xs[n:]


def change() -> None:
    global STATE
    STATE |= {"b": 2}
    STATE = STATE | {"c": 3}
    LOG.append("y")
    del LOG[:1]


def pick(d: dict[str, int]) -> str:
    try:
        k, _ = d.popitem()
    except KeyError:
        return "none"
    return k


def apply(f: Callable[[int], int], xs: list[int]) -> int:
    return max(map(f, xs), default=-1)


def attempt(n: int) -> list[int]:
    xs = [1, 2]
    try:
        xs *= n
        if n > 2:
            raise ValueError("n")
        del xs[0:1]
    except ValueError:
        del xs[2:]
    return xs


print(merge_all([{"a": 1}, {"b": 2, "a": 5}, {}]), merge_all([]))
print(longest_run([1, 1, 0, 1]), longest_run([1, 1, 1]), longest_run([]))
words = ["q", "w", "e"]
trim(words, 1)
print(words)
change()
print(STATE, LOG)
print(pick({}), pick({"z": 1}))
print(apply(lambda v: v * v, [1, -3]), apply(abs, []))
print(attempt(1), attempt(2), attempt(3))
x = {1: "a"} | {2: "b"}
y = max([len(v) for v in x.values()], default=0)
z = x.popitem()
print(x, y, z, z[0], z[1])
big = [0] * 3
big *= 2
big[0] = 1
print(big, len(big))
sets = [{1}, {2}]
sets *= 2
del sets[1:3]
print([sorted(s) for s in sets])
counts: defaultdict[str, int] = defaultdict(int)
for ch in "hello":
    counts[ch] += 1
while len(counts) > 2:
    print(counts.popitem())
print(max(counts.values(), default=0), max(counts, key=lambda c: c, default=""))
least: Optional[int] = min((len(w) for w in words if w != "q"), default=None)
print(least)
