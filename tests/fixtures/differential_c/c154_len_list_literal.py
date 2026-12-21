"""C154: len() of a list literal counts its elements."""


def main() -> int:
    print(len([3, 1, 2]), len(["b", "a"]))
    return 0


if __name__ == "__main__":
    main()
