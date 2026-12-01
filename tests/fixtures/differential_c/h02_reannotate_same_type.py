"""H2: re-annotating a name with the same type assigns it."""


def main() -> int:
    x: int = 1
    x: int = 2
    print(x)
    return 0


if __name__ == "__main__":
    main()
