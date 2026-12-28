from collections import defaultdict


def main() -> None:
    edges = [(1, 2), (1, 3), (2, 3), (3, 1)]
    graph: defaultdict[int, list[int]] = defaultdict(list)
    for a, b in edges:
        graph[a].append(b)
    for node, out in graph.items():
        print(node, out)
    print(graph)
    print(graph[9], len(graph), 9 in graph, 10 in graph)
    index = defaultdict(set)
    for w in ["apple", "ant", "bee"]:
        index[w[0]].add(w)
    print(sorted(index["a"]), sorted(index.keys()))
    for k in sorted(graph):
        print(k, graph[k])
    print({k: len(v) for k, v in graph.items()})
    print([k for k in graph], [len(v) for v in graph.values()])
    del graph[9]
    print(graph.get(9), graph.get(1), dict(graph))
    graph.clear()
    print(graph, bool(graph))


if __name__ == "__main__":
    main()
