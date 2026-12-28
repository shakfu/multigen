"""C524: refused: a __hash__() that computes a value."""


class A:
    def __init__(self, x: int) -> None:
        self.x = x

    def __eq__(self, o: object) -> bool:
        return isinstance(o, A) and self.x == o.x

    def __hash__(self) -> int:
        return hash(self.x) % 7


def main() -> None:
    s: set[A] = set()
    print(len(s))


if __name__ == "__main__":
    main()
