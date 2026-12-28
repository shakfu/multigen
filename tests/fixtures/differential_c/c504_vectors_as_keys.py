"""C504: an ordered frozen dataclass with __add__, as key, element and part of a tuple."""

from dataclasses import dataclass


@dataclass(frozen=True, order=True)
class V:
    x: int
    y: int

    def __add__(self, o: "V") -> "V":
        return V(self.x + o.x, self.y + o.y)


DIRS = [V(0, 1), V(1, 0), V(0, -1), V(-1, 0)]


def fill(walls: set[V], start: V, n: int) -> dict[V, int]:
    dist = {start: 0}
    todo = [start]
    i = 0
    while i < len(todo):
        p = todo[i]
        i += 1
        for d in DIRS:
            q = p + d
            if 0 <= q.x < n and 0 <= q.y < n and q not in walls and q not in dist:
                dist[q] = dist[p] + 1
                todo.append(q)
    return dist


def main() -> None:
    walls = {V(1, y) for y in range(4)} | {V(3, y) for y in range(1, 5)}
    d = fill(walls, V(0, 0), 5)
    print(len(d), max(d.values()), d.get(V(4, 4)), max(d))
    print(sorted(d)[:3])
    pairs = {(V(1, 2), 3): "a", (V(1, 2), 4): "b"}
    print(pairs[(V(1, 2), 4)], len(pairs))


if __name__ == "__main__":
    main()
