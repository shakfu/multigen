"""C138: an int passed to a bool parameter is refused; CPython prints 3, C printed True."""


def same(b: bool) -> bool:
    return b


def main() -> int:
    print(same(3))
    return 0


if __name__ == "__main__":
    main()
