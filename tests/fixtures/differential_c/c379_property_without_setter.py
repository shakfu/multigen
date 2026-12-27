"""C379: Python raises AttributeError."""


class A:
    @property
    def n(self) -> int:
        return 1


def main() -> None:
    a = A()
    a.n = 3


if __name__ == "__main__":
    main()
