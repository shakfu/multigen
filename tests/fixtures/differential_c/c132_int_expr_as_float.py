"""C132: an int-valued call in a float slot is refused."""


def main() -> int:
    xs: list[int] = [1, 2]
    x: float = len(xs)
    print(x)
    return 0


if __name__ == "__main__":
    main()
