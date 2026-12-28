"""C627: closures and lambdas from instance, class and static methods."""

from typing import Callable


class A:
    count = 0

    def __init__(self, n: int) -> None:
        self.n = n

    def make(self) -> Callable[[], int]:
        def g() -> int:
            A.count += 1
            return self.n + A.count

        return g

    @classmethod
    def build(cls, n: int) -> "A":
        return cls(n)

    @staticmethod
    def pick(big: bool) -> Callable[[int], int]:
        return (lambda x: x + 100) if big else (lambda x: x - 100)


def main() -> None:
    fs = [A(i).make() for i in range(3)]
    print([f() for f in fs], A.count)
    mk: Callable[[int], A] = A.build
    print(mk(7).make()())
    print(A.pick(True)(1), A.pick(False)(1))


main()
