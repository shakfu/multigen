"""A name read before its own later `for` binds it raises UnboundLocalError in Python, so it is refused."""


def main() -> None:
    y = 1
    print([x for x in range(3) if y > 0 for y in range(x)])


main()
