"""C359: static and class methods, called on the class and on an instance."""


class T:
    @staticmethod
    def add(a: int, b: int = 2) -> int:
        return a + b

    @classmethod
    def make(cls, n: int) -> "T":
        t = cls()
        t.n = n
        return t

    def __init__(self) -> None:
        self.n = 0

    def go(self) -> int:
        return self.add(self.n) + T.add(1, b=5)


def main() -> None:
    print(T.add(1), T().add(2), T.make(4).go())


if __name__ == "__main__":
    main()
