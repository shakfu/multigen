"""C491: a template that is not a literal."""


def main() -> None:
    s: str = input()
    print(s.format(3))


main()
