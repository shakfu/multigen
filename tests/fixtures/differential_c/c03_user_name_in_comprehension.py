"""C3: a user name read inside a comprehension is not shadowed by its result temp."""


def main() -> int:
    result: int = 10
    ys: list[int] = [x + result for x in range(3)]
    print(ys[2])
    return 0


if __name__ == "__main__":
    main()
