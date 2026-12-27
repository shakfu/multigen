"""C306: dict[str, list[C]] and list[list[C]], with cycles through them."""


def case_nestlist() -> None:
    graph: dict[str, list[tuple[str, int]]] = {}
    for a, b, w in [("a", "b", 1), ("a", "c", 4), ("b", "c", 2)]:
        if a not in graph:
            graph[a] = []
        graph[a].append((b, w))
    print(graph)
    for node in graph:
        for nxt, w in graph[node]:
            print(node, nxt, w)
    graph.setdefault("z", []).append(("q", 0))
    g2: dict[str, list[tuple[str, int]]] = {"a": [("b", 1)], "c": []}
    print(graph, g2, g2["a"][0][1], len(g2["c"]))
    rows: list[list[tuple[int, int]]] = [[(1, 2)], []]
    rows[1].append((3, 4))
    rows.append([(5, 6)])
    print(rows)
    for row in rows:
        for x, y in row:
            print(x + y)


class Node:
    def __init__(self, n: int) -> None:
        self.n: int = n
        self.kids: dict[str, list[Node]] = {}
        self.rows: list[list[Node]] = []


def build() -> int:
    a, b = (Node(1), Node(2))
    a.kids["x"] = [b]
    b.kids["y"] = [a, b]
    a.rows.append([b, a])
    return a.kids["x"][0].kids["y"][0].n


def case_classlist() -> None:
    t = 0
    for i in range(5000):
        t += build()
    print(t)


def main() -> None:
    case_nestlist()
    case_classlist()


if __name__ == "__main__":
    main()
