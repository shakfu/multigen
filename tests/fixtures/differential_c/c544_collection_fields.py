from __future__ import annotations

import collections
from collections import Counter, defaultdict, deque
from dataclasses import dataclass, field


@dataclass
class Job:
    name: str
    tags: Counter[str] = field(default_factory=Counter)
    log: deque[int] = field(default_factory=deque)
    by: defaultdict[str, list[int]] = field(default_factory=lambda: defaultdict(list))


class Node:
    def __init__(self, name: str) -> None:
        self.name = name
        self.next: deque[Node] = deque()
        self.seen: defaultdict[str, int] = defaultdict(int)

    def link(self, other: Node) -> None:
        self.next.append(other)
        self.seen[other.name] += 1


TOTALS: Counter[str] = Counter()


def tally(words: list[str]) -> Counter[str]:
    c: Counter[str] = Counter()
    for w in words:
        c[w] += 1
        TOTALS[w] += 1
    return c


def group(xs: list[int]) -> dict[int, list[int]]:
    out: dict[int, list[int]] = defaultdict(list)
    for x in xs:
        out[x % 3].append(x)
    return out


def drain(q: deque[int]) -> int:
    n = 0
    while len(q) > 0:
        n += q.popleft()
    return n


def main() -> None:
    j = Job("a")
    j.tags["x"] += 1
    j.log.append(3)
    j.by["k"].append(5)
    print(j.tags, j.log, j.by["k"], j.name)
    a, b = Node("a"), Node("b")
    a.link(b)
    b.link(a)
    a.link(a)
    print([n.name for n in a.next], a.seen, a.next[0].next[0].name)
    print(tally(["p", "q", "p"]), tally(["q"]))
    print(TOTALS)
    print(group([1, 2, 3, 4]))
    q = collections.deque(range(5))
    print(drain(q), len(q))
    stacks: list[deque[int]] = [deque() for _ in range(3)]
    stacks[1].append(4)
    stacks[2].appendleft(5)
    print(stacks)
    qs: dict[str, deque[int]] = {}
    qs["a"] = deque([1])
    qs.setdefault("b", deque()).append(3)
    print(qs)


if __name__ == "__main__":
    main()
