"""C146: a str compared with a number is refused; CPython gives False, C crashed."""


def name() -> str:
    return "ab"


def main() -> int:
    print(name() == 1)
    return 0


if __name__ == "__main__":
    main()
