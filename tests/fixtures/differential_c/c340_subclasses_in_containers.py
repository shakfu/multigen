"""C340: subclass instances in lists, dicts, tuples, fields and arguments of the base class."""


class A:
    def __init__(self, n: int) -> None:
        self.n = n

    def f(self) -> int:
        return self.n


class B(A):
    def f(self) -> int:
        return -self.n


class C(A):
    def __init__(self, n: int, s: str) -> None:
        super().__init__(n)
        self.s = s


class Holder:
    def __init__(self, a: A, b: B) -> None:
        self.a: A = a
        self.items: list[A] = [b]
        self.by: dict[str, A] = {"b": b}
        self.opt: A | None = None


def swap(a: A) -> A:
    return a


def two(x: int) -> tuple[A, int]:
    return (B(x), x)


def main() -> None:
    b = B(1)
    h = Holder(b, b)
    print(h.a.f(), h.items[0].f(), h.by["b"].f(), h.a is b)
    h.a = C(5, "x")
    h.opt = B(7)
    if h.opt is not None:
        print(h.opt.f())
    h.items[0] = C(6, "y")
    h.items.insert(0, B(8))
    h.items += [B(9), C(10, "z")]
    h.items.extend([B(11)])
    print([i.f() for i in h.items])
    mixed = [B(1), C(2, "q")]
    print([m.f() for m in mixed], len(mixed))
    m2 = [B(1), B(2)]
    for m in m2:
        print(m.f())
    x = B(3) if len(m2) > 1 else C(4, "k")
    print(x.f())
    t, n = two(4)
    print(t.f(), n)
    y: A = b
    y = C(1, "w")
    print(y.f(), swap(b).f(), swap(C(3, "e")).f())
    h.by["z"] = b
    h.by.setdefault("zz", b)
    print(h.by.get("nope", b).f(), h.by.pop("z").f(), h.items.pop().f())
    r: list[A] = [B(i) for i in range(3)]
    print([q.f() for q in r])
    pairs: list[tuple[str, A]] = [("a", B(1)), ("b", C(2, "t"))]
    for name, obj in pairs:
        print(name, obj.f())
    d2: dict[str, list[A]] = {"k": [B(1)]}
    d2["k"].append(C(3, "v"))
    print([v.f() for v in d2["k"]])
    s = sorted(h.items, key=lambda a: a.f())
    print([v.f() for v in s])


if __name__ == "__main__":
    main()
