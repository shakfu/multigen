"""C415: a loop over a display took the temporary name of an earlier loop over a field."""


class Box:
    def __init__(self) -> None:
        self.xs: list[int] = [1, 2]


def main() -> None:
    b = Box()
    for x in b.xs:
        print(x)
    for y in b.xs:
        print(y)
    for name in ["a", "b"]:
        print(name)


if __name__ == "__main__":
    main()
