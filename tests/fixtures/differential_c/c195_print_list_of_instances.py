"""C195: print() of a list of instances; Python prints addresses."""


class P:
    def __init__(self, x: int) -> None:
        self.x: int = x


def main() -> None:
    ps: list[P] = [P(1), P(2)]
    print(ps)


if __name__ == "__main__":
    main()
