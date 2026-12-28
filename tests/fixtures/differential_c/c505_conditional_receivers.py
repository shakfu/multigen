"""C505: fields and methods of `a if c else b` and `a or b`."""


class N:
    def __init__(self, n: int) -> None:
        self.n = n
        self.kid: "N | None" = None

    def up(self) -> "N":
        self.n += 1
        return self

    def __repr__(self) -> str:
        return f"N{self.n}"


def make(i: int) -> N:
    return N(i)


def f(a: N, c: bool) -> int:
    t = (make(3) if c else a).n
    t += (N(4) if not c else make(9)).up().n
    t += (a or N(5)).n + (make(6) and a).n
    (a if c else make(7)).n = 8
    (make(1) if c else a).up()
    print((a if c else make(7)), [(a or N(5))], (make(2) if c else make(3)).up(), a)
    k = a.kid
    t += (k or make(5)).n
    a.kid = make(2) if c else None
    t += (a.kid or N(50)).n
    return t


def main() -> None:
    a = N(1)
    for i in range(4):
        print(f(a, i % 2 == 0), a)


if __name__ == "__main__":
    main()
