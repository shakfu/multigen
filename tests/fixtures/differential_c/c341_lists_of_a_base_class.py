"""C341: sort, min, max, slices and + on a list of a base class."""


class A:
    def __init__(self, n: int) -> None:
        self.n = n

    def f(self) -> int:
        return self.n


class B(A):
    def f(self) -> int:
        return self.n * 10


class C(A):
    def f(self) -> int:
        return self.n * 100


def main() -> None:
    xs: list[A] = [B(3), C(1), A(7)]
    xs.sort(key=lambda a: a.f(), reverse=True)
    print([x.f() for x in xs], min(xs, key=lambda a: a.f()).n)
    print(sum(x.f() for x in xs), max(x.f() for x in xs))
    ys = [x for x in xs if isinstance(x, (B, C))]
    print(len(ys), [type(y).__name__ for y in ys])
    for i, x in enumerate(xs):
        print(i, x.f())
    for x, k in zip(xs, [1, 2, 3]):
        print(x.f() * k)
    for x in reversed(xs):
        print(x.n)
    zs = xs.copy()
    zs[0] = B(0)
    print(xs[0].f(), zs[0].f(), len(xs + [B(1)]), (xs + [B(2)])[-1].f(), xs[1:][0].f())
    xs = xs + [C(5)]
    print(xs[-1].f())


if __name__ == "__main__":
    main()
