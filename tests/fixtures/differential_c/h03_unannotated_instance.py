"""H3: an unannotated local bound to a constructor call has the class type."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x


def main() -> int:
    p = P(4)
    print(p.x)
    return 0


if __name__ == "__main__":
    main()
