"""C690: REFUSED: a class that inherits from a NamedTuple."""

from typing import NamedTuple


class A(NamedTuple):
    x: int


class B(A):
    def f(self) -> int:
        return self.x


print(B(1).f())
