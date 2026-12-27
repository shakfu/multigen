"""A list from an inner `for` over a set shows the order of the set, so it is refused."""


def main() -> None:
    s = {1, 2}
    print([x + y for x in [1, 2] for y in s])


main()
