"""C225: searching a list[int] for a str is refused."""


def main() -> int:
    xs: list[int] = [2, 3]
    print("a" in xs)
    return 0


if __name__ == "__main__":
    main()
