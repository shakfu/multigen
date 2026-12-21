"""C187: len() of a generator expression; Python raises TypeError, a list would have a length."""


def main() -> None:
    xs: list[int] = [1, 2]
    e: list[int] = []
    print(len(x for x in xs))


if __name__ == "__main__":
    main()
