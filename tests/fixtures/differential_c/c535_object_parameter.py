"""C535: refused: a parameter of type object."""


class S:
    def __init__(self) -> None:
        self.xs: list[int] = [1, 2]

    def __contains__(self, v: object) -> bool:
        return v in self.xs


def main() -> None:
    print(1 in S(), "a" in S())


if __name__ == "__main__":
    main()
