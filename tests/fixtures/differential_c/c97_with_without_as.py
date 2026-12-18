"""C97: with open(...) without an as binding is refused."""


def main() -> int:
    with open("c97.txt", "w"):
        print("in")
    return 0


if __name__ == "__main__":
    main()
