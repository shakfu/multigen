"""C271: elements with equal keys keep the order they come in, which for a set is not reproduced."""


def main() -> int:
    s: set[str] = {"pear", "fig", "kiwi"}
    print(sorted(s, key=len))
    return 0


if __name__ == "__main__":
    main()
