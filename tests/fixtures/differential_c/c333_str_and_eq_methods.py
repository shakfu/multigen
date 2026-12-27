"""C333: print, str() and == call __str__, __repr__ and __eq__, also through the base."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x

    def __str__(self) -> str:
        return f"P({self.x})"

    def __eq__(self, other: object) -> bool:
        if not isinstance(other, P):
            return NotImplemented
        return self.x == other.x


class Q(P):
    def __init__(self, x: int, y: int) -> None:
        super().__init__(x)
        self.y = y

    def __str__(self) -> str:
        return "Q" + super().__str__() + str(self.y)


class R:
    def __init__(self, v: int) -> None:
        self.v = v

    def __repr__(self) -> str:
        return f"R<{self.v}>"


def main() -> None:
    ps: list[P] = [P(1), Q(1, 2), P(3)]
    for p in ps:
        print(p, str(p), f"{p}!")
    print(ps[0] == ps[1], ps[0] == ps[2], ps[0] != ps[2])
    print(R(4), f"{R(5)}", str(R(6)))


if __name__ == "__main__":
    main()
