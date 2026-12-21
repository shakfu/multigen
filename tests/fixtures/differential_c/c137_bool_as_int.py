"""C137: a bool in an int slot is refused; CPython prints True, C printed 1."""


def main() -> int:
    x: int = True
    print(x)
    return 0


if __name__ == "__main__":
    main()
