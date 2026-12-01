"""H8: list.pop() used as a print argument."""


def main() -> int:
    xs: list[int] = [1, 2]
    print(xs.pop())
    return 0


if __name__ == "__main__":
    main()
