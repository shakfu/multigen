"""C622: nonlocal variables of type int | None, list | None, tuple, bool and float."""


def main() -> None:
    x: int | None = None
    names: list[str] | None = None

    def fill() -> None:
        nonlocal x, names
        x = 4
        if names is None:
            names = []
        names.append("n" + str(x))

    fill()
    fill()
    print(x, names)
    pair = (1, "a")

    def swap() -> None:
        nonlocal pair
        pair = (pair[0] + 1, pair[1] * 2)

    swap()
    swap()
    print(pair)
    flag = False

    def toggle() -> bool:
        nonlocal flag
        flag = not flag
        return flag

    print(toggle(), toggle(), flag)
    ratio = 1.5

    def scale(by: float) -> None:
        nonlocal ratio
        ratio *= by

    scale(2.0)
    print(ratio)


main()
