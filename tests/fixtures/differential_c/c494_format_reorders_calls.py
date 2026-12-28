"""C494: Python calls `b` last, and the text shows it first."""


def show(s: str) -> str:
    print(s)
    return s


def main() -> None:
    print("{1} {0}".format(show("a"), show("b")))


main()
