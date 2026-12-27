"""C305: sets of tuples."""


def case_sets() -> None:
    s: set[tuple[int, int]] = set()
    s.add((1, 2))
    s.add((1, 2))
    s.add((0, 5))
    print(len(s), (1, 2) in s, (2, 1) in s, sorted(s))
    s.discard((8, 8))
    s.remove((1, 2))
    try:
        s.remove((1, 2))
    except KeyError as e:
        print("no", e)
    u = {(3, "a"), (3, "b"), (3, "a")}
    print(len(u), sorted(u), min(u), max(u))
    print(sum((x for x, y in s)))
    w = {(i % 2, i % 3) for i in range(20)}
    print(len(w), sorted(w))
    print(len(set([(1, 1), (1, 1)])))


def solve(grid: list[str]) -> int:
    h, w = (len(grid), len(grid[0]))
    seen: set[tuple[int, int]] = {(0, 0)}
    dist: dict[tuple[int, int], int] = {(0, 0): 0}
    queue: list[tuple[int, int]] = [(0, 0)]
    while queue:
        r, c = queue.pop(0)
        if (r, c) == (h - 1, w - 1):
            return dist[r, c]
        for dr, dc in ((0, 1), (1, 0), (0, -1), (-1, 0)):
            nr, nc = (r + dr, c + dc)
            if 0 <= nr and nr < h and (0 <= nc) and (nc < w) and (grid[nr][nc] != "#") and ((nr, nc) not in seen):
                seen.add((nr, nc))
                dist[nr, nc] = dist[r, c] + 1
                queue.append((nr, nc))
    return -1


def case_bfs() -> None:
    print(solve(["..#", "#..", "#.."]), solve([".#", "#."]))


def case_mutloop() -> None:
    s: set[tuple[int, str]] = {(1, "a")}
    xs = [(1, "a"), (2, "b")]
    for t in xs:
        xs.remove(t)
        print(t)
    for t in xs[:]:
        s.add(t)
        xs.remove(t)
        print(t, len(s))
    ys = sorted(s)
    first = ys[0]
    s.remove(first)
    print(first, len(s))
    s.clear()
    print(ys)
    d: dict[tuple[int, str], int] = {(1, "k"): 2}
    for k in sorted(d):
        del d[k]
        print(k, len(d))


class C:
    def __init__(self) -> None:
        self.d: dict[tuple[str, int], int] = {}
        self.s: set[tuple[str, int]] = set()
        self.last: tuple[str, int] = ("", 0)

    def take(self, k: tuple[str, int]) -> int:
        self.last = k
        v = self.d.pop(k)
        self.s.add(k)
        return v


def case_keepkey() -> None:
    c = C()
    for i in range(4):
        c.d["k" + str(i), i] = i * 10
    for k in sorted(c.d):
        print(c.take(k), k, c.last)
    print(len(c.d), sorted(c.s))
    k = c.last
    c.s.discard(k)
    print(k, len(c.s), k in c.s)


def main() -> None:
    case_sets()
    case_bfs()
    case_mutloop()
    case_keepkey()


if __name__ == "__main__":
    main()
