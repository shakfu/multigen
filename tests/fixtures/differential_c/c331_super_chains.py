"""C331: super() through three classes, inherited defaults, and the class name of a value."""


class A:
    def __init__(self, x: int) -> None:
        self.x = x
        self.log: list[int] = [x]

    def f(self) -> int:
        return self.x

    def g(self, n: int = 2) -> int:
        return self.f() * n


class B(A):
    def f(self) -> int:
        return super().f() + 10


class C(B):
    def __init__(self, x: int, y: int) -> None:
        super().__init__(x + 1)
        self.y = y
        self.log.append(y)

    def f(self) -> int:
        return super().f() + self.y


def pick(n: int) -> A:
    if n == 0:
        return A(1)
    if n == 1:
        return B(2)
    return C(3, 4)


def main() -> None:
    for i in range(3):
        p = pick(i)
        print(p.f(), p.g(), p.g(3), p.g(n=4), p.log)
        print(type(p).__name__, p.__class__.__name__, isinstance(p, B), isinstance(p, (C, B)))
    d: dict[str, A] = {"a": A(5), "b": B(6)}
    d["c"] = C(7, 8)
    for k in sorted(d):
        print(k, d[k].f())
    items = [a.g() for a in d.values()]
    print(items)
    best = max(d.values(), key=lambda a: a.f())
    print(best.x)


if __name__ == "__main__":
    main()
