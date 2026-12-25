"""C258: any() over a set whose condition may raise."""


def main() -> int:
    s: set[int] = {4, 0, 9}
    print(any(8 // x > 1 for x in s))
    return 0


if __name__ == "__main__":
    main()
