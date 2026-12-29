from __future__ import annotations

from collections import defaultdict
from dataclasses import dataclass, field
from typing import Callable, Dict, List, NamedTuple, Optional, TypeAlias, Union

Point = tuple[int, int]
Path = List[Point]
Maybe = Optional[Point]
Other = Point | None
Op = Callable[[int, int], int]
Table = Dict[str, "Path"]
Name: TypeAlias = "str"
Text = str
Number = int
Links = dict[str, list["Node"]]


@dataclass
class Node:
    name: Name
    at: Point = (0, 0)
    links: list[Node] = field(default_factory=list)


Tree = Node
Walk = list[Tree]


class Pair(NamedTuple):
    first: Point
    second: Maybe = None


def apply(op: Op, a: Number, b: Number) -> Number:
    return op(a, b)


def far(path: Path) -> Maybe:
    best: Maybe = None
    for p in path:
        if best is None or p > best:
            best = p
    return best


def label(x: Text) -> "Text":
    return x.upper()


def grow(node: Tree) -> Walk:
    node.links.append(Tree("child", (1, 2)))
    return [node] + node.links


def main() -> None:
    path: Path = [(1, 2), (3, 4), (0, 9)]
    table: Table = {"a": path}
    counts: defaultdict[Point, int] = defaultdict(int)
    for p in [*path, *path[:1]]:
        counts[p] += 1
    print(far(path), far([]), table, dict(counts))
    print(apply(lambda a, b: a * b, 3, 4), label("abc"))
    print(grow(Node("root")))
    links: Links = {"x": [Node("n")]}
    print(links["x"][0].name, Pair((1, 2)), Pair((1, 2), (3, 4)).second)
    o: Other = (5, 6)
    print(o, Number("12") + 1, Text(4))


main()
