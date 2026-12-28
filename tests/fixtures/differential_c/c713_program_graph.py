"""Shortest paths, components and search on a generated road map and a grid."""

from collections import defaultdict, deque
from typing import NamedTuple


class Edge(NamedTuple):
    to: int
    cost: int


def _less(a: tuple[int, int], b: tuple[int, int]) -> bool:
    return a < b


def heappush(heap: list[tuple[int, int]], item: tuple[int, int]) -> None:
    heap.append(item)
    pos = len(heap) - 1
    while pos > 0:
        parent = (pos - 1) >> 1
        if not item < heap[parent]:
            break
        heap[pos] = heap[parent]
        pos = parent
    heap[pos] = item


def heappop(heap: list[tuple[int, int]]) -> tuple[int, int]:
    last = heap.pop()
    if not heap:
        return last
    top = heap[0]
    end = len(heap)
    pos = 0
    child = 1
    while child < end:
        if child + 1 < end and not heap[child] < heap[child + 1]:
            child += 1
        heap[pos] = heap[child]
        pos = child
        child = 2 * pos + 1
    heap[pos] = last
    while pos > 0:
        parent = (pos - 1) >> 1
        if not last < heap[parent]:
            break
        heap[pos] = heap[parent]
        pos = parent
    heap[pos] = last
    return top


class Graph:
    def __init__(self) -> None:
        self.edges: defaultdict[int, list[Edge]] = defaultdict(list)

    def connect(self, a: int, b: int, cost: int) -> None:
        self.edges[a].append(Edge(b, cost))
        self.edges[b].append(Edge(a, cost))

    def distances(self, start: int) -> dict[int, int]:
        best: dict[int, int] = {start: 0}
        heap: list[tuple[int, int]] = [(0, start)]
        while heap:
            distance, node = heappop(heap)
            if distance > best[node]:
                continue
            for edge in self.edges[node]:
                further = distance + edge.cost
                if edge.to not in best or further < best[edge.to]:
                    best[edge.to] = further
                    heappush(heap, (further, edge.to))
        return best

    def components(self) -> list[list[int]]:
        seen: set[int] = set()
        found: list[list[int]] = []
        for start in sorted(self.edges):
            if start in seen:
                continue
            seen.add(start)
            stack = [start]
            members: list[int] = []
            while stack:
                node = stack.pop()
                members.append(node)
                for to, _ in self.edges[node]:
                    if to not in seen:
                        seen.add(to)
                        stack.append(to)
            found.append(sorted(members))
        return found


def build(nodes: int, roads: int) -> Graph:
    graph = Graph()
    state = 12345
    for _ in range(roads):
        state = (state * 1103515245 + 12345) % 2147483648
        a = (state >> 8) % nodes
        state = (state * 1103515245 + 12345) % 2147483648
        b = (state >> 8) % nodes
        if a != b:
            graph.connect(a, b, 1 + state % 97)
    return graph


class Grid:
    def __init__(self, rows: list[str]) -> None:
        self.rows = rows
        self.height = len(rows)
        self.width = len(rows[0])

    def find(self, mark: str) -> tuple[int, int] | None:
        for y, row in enumerate(self.rows):
            x = row.find(mark)
            if x >= 0:
                return (x, y)
        return None

    def around(self, point: tuple[int, int]) -> list[tuple[int, int]]:
        x, y = point
        steps = [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]
        return [(a, b) for a, b in steps if 0 <= a < self.width and 0 <= b < self.height and self.rows[b][a] != "#"]

    def path(self, start: tuple[int, int], goal: tuple[int, int]) -> list[tuple[int, int]]:
        came: dict[tuple[int, int], tuple[int, int] | None] = {start: None}
        queue: deque[tuple[int, int]] = deque([start])
        while queue:
            point = queue.popleft()
            if point == goal:
                break
            for near in self.around(point):
                if near not in came:
                    came[near] = point
                    queue.append(near)
        if goal not in came:
            return []
        path: list[tuple[int, int]] = []
        at: tuple[int, int] | None = goal
        while at is not None:
            path.append(at)
            at = came[at]
        path.reverse()
        return path


def maze(size: int) -> list[str]:
    rows: list[str] = []
    state = 99
    for y in range(size):
        row = ""
        for x in range(size):
            state = (state * 1103515245 + 12345) % 2147483648
            if (x, y) == (0, 0):
                row += "S"
            elif (x, y) == (size - 1, size - 1):
                row += "G"
            else:
                row += "#" if (state >> 10) % 100 < 15 else "."
        rows.append(row)
    return rows


def main() -> None:
    graph = build(20000, 24000)
    parts = graph.components()
    parts.sort(key=len, reverse=True)
    print(len(parts), [len(part) for part in parts[:5]])
    total = 0
    for start in parts[0][:6]:
        best = graph.distances(start)
        far = max(best, key=lambda node: (best[node], node))
        total += sum(best.values())
        print(start, "->", far, best[far])
    print(total)
    grid = Grid(maze(40))
    start_at, goal = grid.find("S"), grid.find("G")
    if start_at is None or goal is None:
        print("no start or goal")
        return
    for _ in range(3):
        path = grid.path(start_at, goal)
    print(len(path), path[:3], path[-1:])


if __name__ == "__main__":
    main()
