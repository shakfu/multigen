"""C342: __str__ methods that format fields holding the base class."""


class E:
    def __init__(self, v: int) -> None:
        self.v = v

    def __str__(self) -> str:
        return "E" + str(self.v)


class L(E):
    def __init__(self, l: E, r: E) -> None:
        super().__init__(0)
        self.l = l
        self.r = r

    def __str__(self) -> str:
        return f"({self.l} + {self.r})"


def main() -> None:
    e: E = L(E(1), L(E(2), E(3)))
    print(e)
    print("got", e, sep="|", end=";\n")
    s = "x" + str(e) + f"{e} {e.v}"
    print(s)
    o: E | None = None
    print(o)
    o = e
    print(o, f"<{o}>")


if __name__ == "__main__":
    main()
