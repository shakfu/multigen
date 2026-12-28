"""C522: refused: an instance of a class that defines __eq__() alone cannot be hashed."""


class A:
    def __init__(self, x: int) -> None:
        self.x = x

    def __eq__(self, o: object) -> bool:
        return isinstance(o, A) and self.x == o.x


def main() -> None:
    s = {A(1)}
    print(len(s))


if __name__ == "__main__":
    main()
