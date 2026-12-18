"""C66: chr() of a surrogate stops: UTF-8 cannot represent it."""


def main() -> int:
    print("before")
    print(len(chr(0xD800)))
    return 0


if __name__ == "__main__":
    main()
