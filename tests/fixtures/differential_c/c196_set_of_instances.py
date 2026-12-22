"""C196: a set of instances; only lists and dicts of instances are translated."""


class P:
    def __init__(self, x: int) -> None:
        self.x: int = x


def main() -> None:
    s: set[P] = set()
    print(len(s))


if __name__ == "__main__":
    main()
