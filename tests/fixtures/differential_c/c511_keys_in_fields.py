"""C511: keys in class attributes, fields and module variables, and dict comprehensions of them."""

from dataclasses import dataclass


@dataclass(frozen=True)
class T:
    kind: str
    pos: tuple[int, int]


class G:
    cache: dict[T, int] = {}

    def __init__(self) -> None:
        self.seen: set[T] = set()
        self.idx: dict[T, list[T]] = {}

    def add(self, t: T) -> bool:
        if t in self.seen:
            return False
        self.seen.add(t)
        self.idx.setdefault(T(t.kind, (0, 0)), []).append(t)
        G.cache[t] = G.cache.get(t, 0) + 1
        return True


SEEN: dict[T, str] = {T("m", (0, 0)): "mod"}


def main() -> None:
    g = G()
    print([g.add(T("ab"[i % 2], (i % 3, 1))) for i in range(8)])
    print(g.idx[T("a", (0, 0))], len(g.seen), len(G.cache))
    print(SEEN, SEEN[T("m", (0, 0))])
    SEEN[T("n", (1, 1))] = "x"
    for k, v in SEEN.items():
        print(k.kind, k.pos[0], v)
    inv = {v: k for k, v in SEEN.items()}
    print(inv, {T("q", (i, i)): i for i in range(2)})
    print(sorted(len(v) for v in g.idx.values()), list(SEEN)[0], list(SEEN.keys())[-1])
    kinds = {t.kind for t in g.seen}
    print(sorted(kinds), len(g.seen - {T("a", (0, 1))}), {T("a", (0, 1))} <= g.seen)


if __name__ == "__main__":
    main()
