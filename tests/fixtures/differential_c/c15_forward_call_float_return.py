"""C15: a call to a function defined later keeps its float return type."""


def main() -> int:
    y: float = half(5)
    print(y)
    return 0


def half(n: int) -> float:
    return n / 2


if __name__ == "__main__":
    main()
