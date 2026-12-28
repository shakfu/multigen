"""C498: operators that a base defines, for instances of its subclasses."""


class Base:
    def __init__(self, n: int) -> None:
        self.n = n

    def __add__(self, o: "Base") -> "Base":
        return Base(self.n + o.n)

    def __lt__(self, o: "Base") -> bool:
        return self.key() < o.key()

    def key(self) -> int:
        return self.n

    def __repr__(self) -> str:
        return f"B{self.key()}"


class Neg(Base):
    def key(self) -> int:
        return -self.n


class Loud(Base):
    def __repr__(self) -> str:
        return "L!" + super().__repr__()


def main() -> None:
    xs: list[Base] = [Base(3), Neg(5), Loud(1), Neg(2)]
    print(xs, sorted(xs), xs[1] < xs[0], max(xs), Neg(4) + Loud(2))
    xs.sort(reverse=True)
    print(xs)
    d = {"a": Neg(1), "b": Neg(7)}
    print(d, d["a"] < d["b"], [Loud(4)])
    t = (Loud(4), 1)
    print(t)


if __name__ == "__main__":
    main()
