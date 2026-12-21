"""C159: a float appended to a bare `list` is refused; the message names the bare annotation, not int()."""


def main() -> int:
    xs: list = []
    xs.append(1.5)
    print(xs[0])
    return 0


if __name__ == "__main__":
    main()
