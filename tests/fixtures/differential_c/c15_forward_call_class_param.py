"""C15: a function defined later takes a class-typed parameter."""


class P:
    def __init__(self, x: float) -> None:
        self.x = x


def main() -> int:
    p: P = P(2.5)
    print(scale(p))
    return 0


def scale(p: P) -> float:
    return p.x * 2.0


if __name__ == "__main__":
    main()
