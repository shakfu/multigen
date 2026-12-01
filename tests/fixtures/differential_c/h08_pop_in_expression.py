"""H8: list.pop() used inside an expression."""


def main() -> int:
    xs: list[int] = [1, 2]
    y: int = 1 + xs.pop()
    print(y)
    return 0


if __name__ == "__main__":
    main()
