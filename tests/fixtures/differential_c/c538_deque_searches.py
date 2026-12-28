from collections import deque


def bfs(graph: dict[int, list[int]], start: int) -> list[int]:
    seen = {start}
    queue = deque([start])
    order: list[int] = []
    while queue:
        node = queue.popleft()
        order.append(node)
        for n in graph[node]:
            if n not in seen:
                seen.add(n)
                queue.append(n)
    return order


def grid(rows: list[str]) -> int:
    queue: deque[tuple[int, int, int]] = deque()
    queue.append((0, 0, 0))
    seen: set[tuple[int, int]] = {(0, 0)}
    while queue:
        r, c, d = queue.popleft()
        if r == len(rows) - 1 and c == len(rows[0]) - 1:
            return d
        for dr, dc in [(0, 1), (1, 0), (0, -1), (-1, 0)]:
            nr, nc = r + dr, c + dc
            if 0 <= nr < len(rows) and 0 <= nc < len(rows[0]) and rows[nr][nc] == "." and (nr, nc) not in seen:
                seen.add((nr, nc))
                queue.append((nr, nc, d + 1))
    return -1


def main() -> None:
    print(bfs({0: [1, 2], 1: [3], 2: [3], 3: []}, 0))
    print(grid(["..#", "...", "#.."]))


if __name__ == "__main__":
    main()
