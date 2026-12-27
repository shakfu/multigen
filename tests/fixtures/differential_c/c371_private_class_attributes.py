"""C371: each class has its own `__tag`."""


class A:
    __n: int = 0
    __tag = "a"

    def tag(self) -> str:
        return self.__tag

    @classmethod
    def up(cls) -> int:
        A.__n += 1
        return cls.__n


class B(A):
    __tag = "b"

    def tag2(self) -> str:
        return self.__tag + self.tag()


def main() -> None:
    A.up()
    print(A.up(), B().tag2())


if __name__ == "__main__":
    main()
