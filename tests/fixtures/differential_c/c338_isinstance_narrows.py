"""C338: isinstance() gives access to the subclass's fields wherever the test holds."""


class A:
    def __init__(self, n: int) -> None:
        self.n = n


class B(A):
    def __init__(self, n: int) -> None:
        super().__init__(n)
        self.b = n * 2


class C(A):
    def __init__(self, n: int) -> None:
        super().__init__(n)
        self.c = "c" + str(n)


def kind(x: A) -> str:
    if isinstance(x, (B, C)):
        return "bc"
    return "a"


def f(x: A, y: A) -> int:
    if isinstance(x, B) and isinstance(y, B):
        return x.b + y.b
    if isinstance(x, B) or isinstance(y, B):
        return 1
    if not isinstance(x, C) or not isinstance(y, C):
        return 2
    return len(x.c + y.c)


def g(xs: list[A]) -> int:
    t = 0
    for x in xs:
        if not isinstance(x, B):
            continue
        t += x.b
        x.b = 100
        x.n += 1
    i = 0
    while i < len(xs):
        x = xs[i]
        t += x.b if isinstance(x, B) else -1
        i += 1
    return t


def main() -> None:
    xs: list[A] = [A(1), B(2), C(3)]
    print([kind(x) for x in xs])
    for x in xs:
        print([f(x, y) for y in xs])
    print(g(xs), xs[1].n)
    print({x.n: x.b for x in xs if isinstance(x, B)})


if __name__ == "__main__":
    main()
