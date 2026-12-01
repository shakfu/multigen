"""C12: a return inside __init__."""


class Box:
    def __init__(self, n: int) -> None:
        self.n = n
        if n < 0:
            return


def main() -> int:
    b: Box = Box(1)
    print(b.n)
    return 0


if __name__ == "__main__":
    main()
