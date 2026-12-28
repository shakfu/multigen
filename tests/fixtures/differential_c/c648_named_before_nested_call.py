"""C648: `:=` binds a variable that the called function reads."""


def main() -> None:
    n = 1

    def g(y: int) -> int:
        return n * 100 + y

    print(g(n := 5), n)


main()
