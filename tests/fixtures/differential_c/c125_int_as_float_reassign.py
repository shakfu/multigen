"""C125: an int assigned to a variable declared float is refused."""


def main() -> int:
    x: float = 0.5
    x = 2
    print(x)
    return 0


if __name__ == "__main__":
    main()
