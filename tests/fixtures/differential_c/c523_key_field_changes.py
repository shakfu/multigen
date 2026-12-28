"""C523: refused: a field that __hash__() reads changes later."""


class A:
    def __init__(self, x: int) -> None:
        self.x = x

    def __eq__(self, o: object) -> bool:
        return isinstance(o, A) and self.x == o.x

    def __hash__(self) -> int:
        return hash(self.x)

    def up_new(self) -> None:
        self.x += 1


def main() -> None:
    s: set[A] = set()
    print(len(s))


if __name__ == "__main__":
    main()
