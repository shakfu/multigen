"""C515: dataclass order, total_ordering, and sorting by a reflected __gt__()."""

from dataclasses import dataclass
from functools import total_ordering


@dataclass(order=True)
class P:
    pr: int
    name: str


@total_ordering
class T:
    def __init__(self, n: int, tag: str = "") -> None:
        self.n = n
        self.tag = tag

    def __eq__(self, o: object) -> bool:
        return isinstance(o, T) and self.n == o.n

    def __lt__(self, o: object) -> bool:
        if not isinstance(o, T):
            return NotImplemented
        return self.n < o.n

    def __repr__(self) -> str:
        return f"T{self.n}{self.tag}"


class G:
    def __init__(self, n: int) -> None:
        self.n = n

    def __gt__(self, o: "G") -> bool:
        return self.n > o.n

    def __repr__(self) -> str:
        return f"G{self.n}"


def main() -> None:
    ps = [P(2, "b"), P(1, "z"), P(2, "a"), P(1, "z")]
    print(sorted(ps))
    print(sorted(ps, reverse=True))
    ps.sort()
    print(
        ps,
        min(ps),
        max(ps),
        P(1, "a") < P(1, "b"),
        P(1, "a") >= P(1, "b"),
        P(2, "a") <= P(2, "a"),
        P(3, "") > P(2, "z"),
    )
    ts = [T(3, "a"), T(1, "b"), T(3, "c"), T(2, "d"), T(1, "e"), T(3, "f")]
    print(sorted(ts), sorted(ts, reverse=True), min(ts), max(ts))
    print(T(1) > T(2), T(1) >= T(1), T(1) <= T(0), T(1) < T(2), 1 < 2 < 3, T(1) < T(2) < T(3), T(1) < T(3) < T(2))
    print(min(T(4, "x"), T(4, "y"), T(9)), max(T(4, "x"), T(4, "y")))
    gs = [G(3), G(1), G(2)]
    gs.sort()
    print(gs, max(gs), min(gs), G(1) < G(2))
    print(sorted(ps, key=lambda p: (p.name, p)))
    ws = sorted([(T(2), 1), (T(1), 2)], key=lambda t: t[0])
    print([w[1] for w in ws])
    print(sorted(p for p in ps if p.pr > 1))


if __name__ == "__main__":
    main()
