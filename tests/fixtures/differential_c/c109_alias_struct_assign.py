"""C109: a field store through a second name for an instance is refused."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x

    def bump(self) -> None:
        self.x += 1


def touch(p: P) -> None:
    p.x = 50


def main() -> int:
    a: P = P(1)
    b: P = a
    b.x = 5
    b.bump()
    print(a.x, b.x)
    touch(a)
    print(a.x)
    return 0


if __name__ == "__main__":
    main()
