"""`:=` that rebinds the target of the same `+=` is refused."""


def main() -> None:
    n = 1
    n += (n := 3)
    print(n)


main()
