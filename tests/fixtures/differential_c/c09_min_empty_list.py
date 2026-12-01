"""C9: min of an empty list raises ValueError."""


def main() -> int:
    xs: list[int] = []
    print(min(xs))
    return 0


if __name__ == "__main__":
    main()
