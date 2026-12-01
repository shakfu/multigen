"""H8: pop() on an empty list raises IndexError."""


def main() -> int:
    xs: list[int] = [1]
    print(xs.pop())
    print(xs.pop())
    return 0


if __name__ == "__main__":
    main()
