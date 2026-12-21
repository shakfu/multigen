"""C141: an int returned from a function declared str is refused; it failed to build."""


def name() -> str:
    return 3


def main() -> int:
    print(name())
    return 0


if __name__ == "__main__":
    main()
