"""C590: Dijkstra's algorithm on a dict literal with an empty dict among its values."""


def dijkstra(graph: dict[str, dict[str, int]], start: str) -> dict[str, int]:
    dist: dict[str, int] = {node: 10**9 for node in graph}
    dist[start] = 0
    seen: set[str] = set()
    while len(seen) < len(graph):
        best = ""
        for node in graph:
            if node not in seen and (best == "" or dist[node] < dist[best]):
                best = node
        seen.add(best)
        for other, weight in graph[best].items():
            if dist[best] + weight < dist[other]:
                dist[other] = dist[best] + weight
    return dist


def invert(graph: dict[str, dict[str, int]]) -> dict[str, dict[str, int]]:
    out: dict[str, dict[str, int]] = {n: {} for n in graph}
    for a, edges in graph.items():
        for b, w in edges.items():
            out[b][a] = w
    return out


def main() -> None:
    g = {"a": {"b": 7, "c": 3}, "b": {"d": 2}, "c": {"b": 1, "d": 8}, "d": {}}
    print(dijkstra(g, "a"), invert(g), invert(invert(g)) == g)


if __name__ == "__main__":
    main()
