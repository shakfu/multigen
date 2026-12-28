"""C499: instances as dict keys and set elements by identity, in graph searches."""


class Node:
    def __init__(self, name: str) -> None:
        self.name = name
        self.near: list[Node] = []


def reach(start: Node) -> list[str]:
    seen: set[Node] = set()
    todo = [start]
    out: list[str] = []
    while todo:
        n = todo.pop()
        if n in seen:
            continue
        seen.add(n)
        out.append(n.name)
        for m in n.near:
            if m not in seen:
                todo.append(m)
    return out


def dist(start: Node) -> dict[Node, int]:
    d: dict[Node, int] = {start: 0}
    q = [start]
    for n in q:
        for m in n.near:
            if m not in d:
                d[m] = d[n] + 1
                q.append(m)
    return d


def main() -> None:
    ns = [Node(c) for c in "abcdef"]
    for i in range(5):
        ns[i].near.append(ns[i + 1])
        ns[i + 1].near.append(ns[i // 2])
    print(reach(ns[0]))
    for n, k in dist(ns[0]).items():
        print(n.name, k)
    d = dist(ns[2])
    print(len(d), d[ns[5]], ns[1] in d, Node("a") in d, d.get(ns[0], -1))
    try:
        print(d[Node("z")])
    except KeyError:
        print("missing")


if __name__ == "__main__":
    main()
