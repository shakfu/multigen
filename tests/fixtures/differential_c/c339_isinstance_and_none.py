"""C339: isinstance() of a value that may be None."""


class S:
    pass


class X(S):
    def __init__(self) -> None:
        self.a = 1


class Y(S):
    def __init__(self) -> None:
        self.b = "y"


def d(s: S | None) -> str:
    if isinstance(s, X):
        return str(s.a)
    elif isinstance(s, Y):
        return s.b
    elif s is None:
        return "None"
    else:
        return type(s).__name__


def main() -> None:
    xs: list[S | None] = [X(), None, Y(), S()]
    print([d(x) for x in xs])
    o: S | None = X()
    print(o is not None and isinstance(o, X) and o.a == 1)
    o = None
    print(isinstance(o, X), isinstance(o, S), type(o).__name__)
    o = Y()
    assert isinstance(o, Y)
    print(o.b)
    assert isinstance(o, X), "no"


if __name__ == "__main__":
    main()
