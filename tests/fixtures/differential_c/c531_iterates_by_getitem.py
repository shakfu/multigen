"""C531: refused: a loop over a class that defines only __getitem__()."""


class V:
    def __init__(self, x: int) -> None:
        self.x = x

    def __getitem__(self, i: int) -> int:
        if i > 2:
            raise IndexError("x")
        return i


def main() -> None:
    for i in V(1):
        print(i)


if __name__ == "__main__":
    main()
