"""C506: the order in which operators and their operands run."""


class Loud:
    def __init__(self, n: int) -> None:
        self.n = n

    def __add__(self, o: "Loud") -> "Loud":
        print("add", self.n, o.n)
        return Loud(self.n + o.n)

    def __lt__(self, o: "Loud") -> bool:
        print("lt", self.n, o.n)
        return self.n < o.n

    def __getitem__(self, i: int) -> int:
        print("get", i)
        return self.n + i

    def __setitem__(self, i: int, v: int) -> None:
        print("set", i, v)
        self.n = v

    def __call__(self, x: int) -> int:
        print("call", x)
        return self.n * x

    def __bool__(self) -> bool:
        return self.n != 0


def mk(n: int) -> Loud:
    print("mk", n)
    return Loud(n)


def idx(n: int) -> int:
    print("idx", n)
    return n


def main() -> None:
    a = mk(1) + mk(2) + mk(3)
    print(a.n, mk(4) < mk(5), mk(6) > mk(7))
    a[idx(1)] = idx(2)
    a[3] += 4
    print(a[idx(5)] + a[idx(6)], a(idx(7)), a.n)
    a += mk(8)
    if mk(1) < a and a < mk(9) or mk(0) < mk(1):
        print("yes")
    xs = [mk(i)(i) for i in range(3)]
    print(xs, mk(1)[idx(2)])
    if (b := mk(3) + mk(4)) and b.n > 5:
        print(b.n)
    while a:
        a = Loud(max(a.n - 6, 0))
        print("loop", a.n)


if __name__ == "__main__":
    main()
