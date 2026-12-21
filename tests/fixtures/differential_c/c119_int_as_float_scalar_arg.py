"""C119: an int passed to a float parameter is refused; CPython prints it as an int."""


def same(x: float) -> float:
    return x


def main() -> int:
    print(same(1))
    return 0


if __name__ == "__main__":
    main()
