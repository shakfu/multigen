"""C159: a bare `list` that floats are appended to holds floats."""


def main() -> int:
    xs: list = []
    xs.append(1.5)
    print(xs[0])
    return 0


if __name__ == "__main__":
    main()
