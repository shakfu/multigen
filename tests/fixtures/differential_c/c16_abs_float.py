"""C16: abs() of a float is not truncated."""


def main() -> int:
    x: float = -2.5
    print(abs(x))
    return 0


if __name__ == "__main__":
    main()
