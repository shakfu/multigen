"""C360: cls is the class a class method is called on."""


class A:
    kind = "a"

    @classmethod
    def make(cls) -> "A":
        return cls()

    @classmethod
    def name(cls) -> str:
        return cls.__name__ + cls.kind + str(cls.helper(2))

    @staticmethod
    def helper(n: int) -> int:
        return n * 10

    def show(self) -> str:
        return self.name() + str(self.helper(1))


class B(A):
    kind = "b"

    @staticmethod
    def helper(n: int) -> int:
        return n * 100


def main() -> None:
    print(A.name(), B.name(), A().show(), B().show())
    xs = [A.make(), B.make()]
    for x in xs:
        print(type(x).__name__, x.show(), x.helper(3), x.name())


if __name__ == "__main__":
    main()
