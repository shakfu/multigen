"""C14: an unannotated non-empty set literal is refused, since its elements were dropped."""


def main() -> int:
    s = {1, 2, 3}
    print(len(s))
    return 0


if __name__ == "__main__":
    main()
