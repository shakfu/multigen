"""C380: without super().__init__(text), the text is a tuple."""


class A(Exception):
    def __init__(self, a: int, b: int) -> None:
        self.a = a
        self.b = b


def main() -> None:
    try:
        raise A(1, 2)
    except A as e:
        print(e)


if __name__ == "__main__":
    main()
