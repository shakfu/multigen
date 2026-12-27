"""C292: a list, dict or set that may be None: empty ones, defaults and shared ones."""


def f(a: list[str] | None = None, d: dict[str, int] | None = None, s: set[int] | None = None) -> int:
    if a is None:
        a = []
    if d is None:
        d = {}
    if s is None:
        s = set()
    a.append("x")
    d["k"] = 1
    s.add(4)
    return len(a) + len(d) + len(s)


class Q:
    def __init__(self, items: list[str] | None = None) -> None:
        self.items: list[str] | None = items
        self.names: list[str] = items if items is not None else []
        self.m: dict[str, float] | None = None


def main() -> None:
    print(f(), f(["p", "q"]), f(d={"z": 2}, s={1, 2}))
    e: list[str] | None = []
    print(e, e is None, len(e))
    if e is not None and not e:
        e = ["w"]
    q: Q = Q()
    q.items = []
    q.m = {}
    r: Q = Q(e)
    print(q.items, q.names, q.m, r.items, r.names)
    g: dict[str, list[int] | None] = {}
    g["a"] = []
    g["b"] = None
    g["c"] = [1]
    print(g)


if __name__ == "__main__":
    main()
