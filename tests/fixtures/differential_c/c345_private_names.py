"""C345: each class has its own `self.__x` and `__help()`."""


class A:
    def __init__(self) -> None:
        self.__x = 1

    def get(self) -> int:
        return self.__x + self.__help()

    def __help(self) -> int:
        return 100


class B(A):
    def __init__(self) -> None:
        super().__init__()
        self.__x = 5

    def both(self) -> int:
        return self.__x + self.get() + self.__help()

    def __help(self) -> int:
        return 1000


def main() -> None:
    print(B().both())


if __name__ == "__main__":
    main()
