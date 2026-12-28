"""C526: refused: a subclass has its own __radd__(), which Python calls before __add__()."""


class A:
    def __init__(self, x: int) -> None:
        self.x = x

    def __add__(self, o: "A") -> int:
        return 1

    def __radd__(self, o: "A") -> int:
        return 2


class B(A):
    def __radd__(self, o: "A") -> int:
        return 3


def main() -> None:
    print(A(1) + B(1))


if __name__ == "__main__":
    main()
