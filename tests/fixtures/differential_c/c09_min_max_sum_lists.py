"""C9: min, max and sum over list[int] and list[float] variables."""


def main() -> int:
    xs: list[int] = [3, -7, 5]
    fs: list[float] = [2.5, -1.25]
    print(min(xs))
    print(max(xs))
    print(sum(xs))
    print(min(fs))
    print(max(fs))
    print(sum(fs))
    return 0


if __name__ == "__main__":
    main()
