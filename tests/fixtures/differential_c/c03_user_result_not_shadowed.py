"""C3: a user variable named result survives a comprehension temp."""


def main() -> int:
    result: int = 7
    ys: list[int] = [i for i in range(3)]
    print(result)
    return 0


if __name__ == "__main__":
    main()
