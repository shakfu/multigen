import collections
import typing
from dataclasses import dataclass, field


@dataclass
class P:
    name: str
    q: "collections.deque[int]" = field(default_factory=lambda: collections.deque())


@dataclass
class R:
    c: "typing.Counter[str]"
    d: "typing.DefaultDict[str, int]" = field(default_factory=lambda: collections.defaultdict(int))


def f(c: "typing.Counter[str]", d: "collections.defaultdict[str, int]") -> "collections.Counter[str]":
    d["n"] += len(c)
    return c + collections.Counter("q")


def main() -> None:
    r = R(collections.Counter("ab"))
    r.d["k"] += 2
    print(r.c, r.d, f(r.c, r.d), r.d)
    print(r)


main()
