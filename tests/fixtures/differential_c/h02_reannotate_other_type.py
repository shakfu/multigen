"""H2: re-annotating a name with another type."""


def main() -> int:
    x: int = 1
    print(x)
    x: float = 2.5
    print(x)
    return 0


if __name__ == "__main__":
    main()
