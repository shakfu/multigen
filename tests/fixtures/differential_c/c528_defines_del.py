"""C528: refused: __del__() would not run."""


class C:
    def __init__(self, x: int) -> None:
        self.x = x

    def __del__(self) -> None:
        print("del")


def main() -> None:
    c = C(1)
    print(c.x)


if __name__ == "__main__":
    main()
