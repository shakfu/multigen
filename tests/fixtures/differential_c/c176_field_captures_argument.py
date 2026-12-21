"""C176: a constructor stores its list argument in a field; the caller then resizes the list."""


class B:
    def __init__(self, xs: list[int]) -> None:
        self.items = xs


def main() -> int:
    a: list[int] = [1]
    b = B(a)
    a.append(2)
    print(b.items)
    return 0


if __name__ == "__main__":
    main()
