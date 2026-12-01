"""H6: a slice with a negative step."""


def main() -> int:
    xs: list = [1, 2, 3]
    print(len(xs[::-1]))
    return 0


if __name__ == "__main__":
    main()
