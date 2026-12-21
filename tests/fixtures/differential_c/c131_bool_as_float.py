"""C131: a bool in a float annotated assignment is refused; CPython prints True."""


def main() -> int:
    x: float = True
    print(x)
    return 0


if __name__ == "__main__":
    main()
