"""C128: an int appended to a list[float] is refused."""


def main() -> int:
    xs: list[float] = [0.5]
    xs.append(1)
    print(xs[1])
    return 0


if __name__ == "__main__":
    main()
