"""M6: a free function with '_' in its name and a struct parameter named self."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x


def get_x(self: P) -> int:
    return self.x


def main() -> int:
    p: P = P(3)
    print(get_x(p))
    return 0


if __name__ == "__main__":
    main()
