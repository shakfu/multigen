"""C184: bool() of lists, dicts, sets, fields and call results."""


class Box:
    def __init__(self) -> None:
        self.xs: list[int] = []


def evens(n: int) -> list[int]:
    return [i for i in range(n) if i % 2 == 0]


def main() -> None:
    xs: list[int] = []
    print(bool(xs))
    xs.append(0)
    print(bool(xs))
    d: dict[str, int] = {}
    s: set[int] = {1}
    m: dict[int, int] = {}
    names: list[str] = ["a"]
    print(bool(d), bool(s), bool(m), bool(names))
    b: Box = Box()
    print(bool(b.xs), bool(evens(0)), bool(evens(3)))
    ok: bool = bool(names)
    print(ok, bool(""), bool("x"), bool(0.0), bool(2.5), bool(7), bool(0))
    print(f"{bool(xs)}")


if __name__ == "__main__":
    main()
