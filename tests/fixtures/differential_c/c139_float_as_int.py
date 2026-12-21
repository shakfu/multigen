"""C139: a float in an int slot is refused; CPython prints 2.5, C printed 2."""


def main() -> int:
    x: int = 2.5
    print(x)
    return 0


if __name__ == "__main__":
    main()
