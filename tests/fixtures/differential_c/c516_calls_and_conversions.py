"""C516: __call__, __int__, __float__, __bool__ and __iadd__."""


class Add:
    def __init__(self, n: int) -> None:
        self.n = n

    def __call__(self, x: int, k: int = 2) -> int:
        return self.n + x * k


class M:
    def __init__(self, f: Add) -> None:
        self.f = f
        self.v = f(1)

    def run(self) -> int:
        return self.f(3) + self.f(1, k=5)


class Money:
    def __init__(self, c: int) -> None:
        self.c = c

    def __int__(self) -> int:
        return self.c // 100

    def __float__(self) -> float:
        return self.c / 100

    def __bool__(self) -> bool:
        return self.c != 0

    def __iadd__(self, n: int) -> "Money":
        self.c += n
        return self

    def __str__(self) -> str:
        return f"${float(self):.2f}"


class W:
    def __init__(self) -> None:
        self.m = Money(0)
        self.ms: list[Money] = [Money(1), Money(2)]


def main() -> None:
    f = Add(10)
    print(f(1), f(1, 3), M(f).run(), M(f).v)
    fs = [Add(1), Add(2)]
    print([g(1) for g in fs], sum(g(2) for g in fs))
    m = Money(250)
    k = m
    m += 5
    print(int(m), float(m), m is k, k.c, m, bool(m), not Money(0))
    w = W()
    w.m += 7
    w.ms[0] += 9
    print(w.m, w.ms[0], w.ms[1].c)
    if w.m and not Money(0):
        print("yes")
    z = Money(0) or m
    print(z)
    print("a" if Money(0) else "b", any(x for x in w.ms), all([Money(1), Money(0)]))


if __name__ == "__main__":
    main()
