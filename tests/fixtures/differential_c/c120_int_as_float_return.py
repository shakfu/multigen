"""C120: an int variable returned from a function declared float is refused."""


def f(n: int) -> float:
    return n


def main() -> int:
    print(f(3))
    return 0


if __name__ == "__main__":
    main()
