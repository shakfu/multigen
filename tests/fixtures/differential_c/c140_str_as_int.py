"""C140: a str passed to an int parameter is refused; it failed to build."""


def same(n: int) -> int:
    return n


def main() -> int:
    print(same("ab"))
    return 0


if __name__ == "__main__":
    main()
