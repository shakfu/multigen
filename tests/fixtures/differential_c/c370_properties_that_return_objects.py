"""C370: changing what a property returns changes the object it came from."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x


class Q:
    def __init__(self) -> None:
        self._p = P(1)
        self._ps: list[P] = [P(2)]
        self._m: dict[str, int] = {}
        self._o: P | None = None

    @property
    def p(self) -> P:
        return self._p

    @property
    def fresh(self) -> P:
        return P(9)

    @property
    def ps(self) -> list[P]:
        return self._ps

    @property
    def m(self) -> dict[str, int]:
        return self._m

    @property
    def o(self) -> P | None:
        return self._o

    @property
    def last(self) -> int:
        if not self._ps:
            raise IndexError("empty")
        return self._ps[-1].x


def main() -> None:
    q = Q()
    q.p.x = 5
    q.m["a"] = 1
    q.m["a"] += 2
    print(q.p.x, q.fresh.x, q.ps[0].x, len(q.ps), q.m, q.o is None, q.last)
    q._o = q.p
    if q.o is not None:
        print(q.o.x)
    for z in q.ps:
        print(z.x)
    p = q.p
    q.ps.append(p)
    q._p = P(3)
    print(p.x, q.p.x, q.last)
    q.ps.clear()
    try:
        print(q.last)
    except IndexError as e:
        print(e)


if __name__ == "__main__":
    main()
