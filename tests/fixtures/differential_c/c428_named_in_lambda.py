"""`:=` in a lambda is refused."""


def main() -> None:
    print(sorted([1, 2], key=lambda v: (w := v)))


main()
