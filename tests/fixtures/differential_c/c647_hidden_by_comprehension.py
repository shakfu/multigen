"""C647: a comprehension hides a variable that the called function reads."""


def main() -> None:
    x = 10

    def g(y: int) -> int:
        return x + y

    print([g(x) for x in range(3)], g(1))


main()
