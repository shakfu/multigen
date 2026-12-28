from __future__ import annotations

from collections import Counter, defaultdict, deque
from typing import Optional


class Node:
    def __init__(self, v: int = 0) -> None:
        self.v = v
        self.kids: list[Node] = []


class Tree:
    def __init__(self) -> None:
        self.nodes: defaultdict[str, Node] = defaultdict(Node)
        self.queue = deque(["a", "b"])
        self.hits = Counter[str]() if False else Counter(["z"])

    def visit(self, name: str) -> None:
        self.nodes[name].v += 1
        self.hits[name] += 1
        self.queue.append(name)


def level(root: Node) -> list[list[int]]:
    out: list[list[int]] = []
    q = deque([root])
    while q:
        row: list[int] = []
        for _ in range(len(q)):
            n = q.popleft()
            row.append(n.v)
            q.extend(n.kids)
        out.append(row)
    return out


def window(xs: list[int], k: int) -> list[int]:
    dq: deque[int] = deque()
    out: list[int] = []
    for i, x in enumerate(xs):
        while dq and xs[dq[-1]] <= x:
            dq.pop()
        dq.append(i)
        if dq[0] <= i - k:
            dq.popleft()
        if i >= k - 1:
            out.append(xs[dq[0]])
    return out


def topo(graph: dict[str, list[str]]) -> list[str]:
    indeg: dict[str, int] = defaultdict(int)
    for u in graph:
        for v in graph[u]:
            indeg[v] += 1
    ready = deque(sorted(u for u in graph if indeg[u] == 0))
    done: list[str] = []
    while ready:
        u = ready.popleft()
        done.append(u)
        for v in graph[u]:
            indeg[v] -= 1
            if indeg[v] == 0:
                ready.append(v)
    return done


def anagrams(words: list[str]) -> list[list[str]]:
    groups: dict[str, list[str]] = defaultdict(list)
    for w in words:
        groups["".join(sorted(w))].append(w)
    return list(groups.values())


def first(q: Optional[deque[int]]) -> int:
    return q[0] if q else -1


def main() -> None:
    t = Tree()
    t.visit("a")
    t.visit("a")
    t.visit("c")
    print(t.nodes["a"].v, len(t.nodes), t.hits, t.queue, sorted(t.nodes))
    r = Node(1)
    r.kids = [Node(2), Node(3)]
    r.kids[0].kids.append(Node(4))
    print(level(r))
    print(window([1, 3, -1, -3, 5, 3, 6, 7], 3))
    print(topo({"a": ["b", "c"], "b": ["d"], "c": ["d"], "d": []}))
    print(anagrams(["eat", "tea", "tan", "ate", "nat", "bat"]))
    print(first(None), first(deque()), first(deque([4])))


if __name__ == "__main__":
    main()
