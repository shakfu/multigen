"""C12: control flow inside __init__ is kept."""


class Box:
    def __init__(self, n: int) -> None:
        self.n = 0
        if n > 0:
            self.n = n


def main() -> int:
    b: Box = Box(5)
    print(b.n)
    return 0


if __name__ == "__main__":
    main()
