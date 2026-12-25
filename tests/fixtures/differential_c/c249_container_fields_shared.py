"""C249: dict and set fields are shared with their other holders; an assignment to a field replaces only the field."""

from dataclasses import dataclass
from typing import NamedTuple


@dataclass
class Cfg:
    opts: dict[str, int]
    ids: set[int]
    table: dict[int, list[int]]


class Pair(NamedTuple):
    xs: list[int]
    d: dict[int, int]
    n: int


class Node:
    def __init__(self, name: str, tags: set[str]) -> None:
        self.name: str = name
        self.tags: set[str] = tags
        self.kids: dict[int, "Node"] = {}
        self.last: int = 0
        self.items: list[int] = [1]

    def restart(self, n: int) -> int:
        self.items = [n]
        self.kids = {}
        return n


class Root:
    def __init__(self) -> None:
        self.node: Node = Node("r", set())

    def swap(self) -> int:
        self.node = Node("new", set())
        return 5


def main() -> None:
    opts: dict[str, int] = {"a": 1}
    ids: set[int] = {4}
    table: dict[int, list[int]] = {1: [1, 2]}
    c = Cfg(opts, ids, table)
    opts["b"] = 2
    c.ids.add(5)
    c.table[1].append(3)
    row = table[1]
    c.table[2] = row
    row.append(4)
    print(c.opts, len(ids), table)
    c2 = Cfg({}, set(), {})
    c2.opts["z"] = 1
    c2.ids.add(1)
    c2.table[0] = [0]
    print(c2.opts, len(c2.ids), c2.table)
    p = Pair([1], {}, 3)
    q = p
    q.xs.append(2)
    q.d[2] = 2
    print(p.xs, p.d, p.n)
    tags: set[str] = {"t"}
    n = Node("n", tags)
    tags.add("u")
    n.kids[3] = Node("kid", tags)
    n.kids[3].tags.add("w")
    n.kids[3].kids[4] = n.kids[3]
    print(len(tags), len(n.tags), len(n.kids[3].kids))
    n.items += [n.restart(7), 8]
    print(n.items, len(n.kids))
    r = Root()
    old = r.node
    r.node.last += r.swap()
    print(old.last, r.node.last, r.node.name, old.name)
    xs = [k for k, v in opts.items() if v > 1]
    print(xs)
    kids: dict[int, Node] = {}
    for i in range(3):
        kids[i] = Node(str(i), tags)
    for i, k in kids.items():
        if i == 0:
            kids[1] = Node("replaced", tags)
        print(i, k.name)
    print("a b  c".split(), "a,b".split(","), len("x y".split()))
    parts = "one two three".split()
    same = parts
    same.append("four")
    print(parts, "-".join(parts), "-".join("p q".split()))
    total = 0
    for w in "aa b cccc".split():
        total += len(w)
    print(total)


if __name__ == "__main__":
    main()
