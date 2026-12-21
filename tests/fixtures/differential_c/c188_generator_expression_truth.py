"""C188: an empty generator expression is true; an empty list is false."""


def main() -> None:
    xs: list[int] = [1, 2]
    e: list[int] = []
    print(bool(x for x in e))


if __name__ == "__main__":
    main()
