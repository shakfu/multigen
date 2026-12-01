"""C13: a field assigned a str and an int."""


class P:
    def __init__(self, n: int) -> None:
        self.v = 0
        if n > 0:
            self.v = "pos"


def main() -> int:
    p: P = P(1)
    print(p.v)
    return 0


if __name__ == "__main__":
    main()
