"""C129: an int stored into a list[float] element is refused."""


def main() -> int:
    xs: list[float] = [0.5, 0.5]
    xs[0] = 3
    print(xs[0])
    return 0


if __name__ == "__main__":
    main()
