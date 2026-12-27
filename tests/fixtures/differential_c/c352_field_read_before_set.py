"""C352: a method called by the base's constructor reads a field that is not set yet."""


class A:
    def __init__(self) -> None:
        self.show()


    def show(self) -> None:
        print("A")


class B(A):
    def __init__(self) -> None:
        super().__init__()
        self.name = "b"

    def show(self) -> None:
        print(len(self.name))


def main() -> None:
    B()


if __name__ == "__main__":
    main()
