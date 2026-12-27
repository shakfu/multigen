"""C447: *args in overrides, class methods, dataclasses, exceptions and recursion."""

from abc import ABC, abstractmethod
from dataclasses import dataclass


class Shape(ABC):
    @abstractmethod
    def draw(self, *marks: str, size: int = 1) -> str: ...


class Sq(Shape):
    def draw(self, *marks: str, size: int = 1) -> str:
        return "sq" + "".join(marks) * size


class Ci(Shape):
    def draw(self, *marks: str, size: int = 1) -> str:
        return "ci" + str(len(marks)) + str(size)


@dataclass
class D:
    a: int
    b: int = 0


class Reg:
    count = 0

    @classmethod
    def make(cls, *vals: int, k: int = 1) -> int:
        cls.count += len(vals) * k
        return cls.count


class Bad(Exception):
    def __init__(self, code: int, *, hint: str = "h") -> None:
        super().__init__(f"{code} {hint}")
        self.hint = hint


def err(*xs: int) -> int:
    if not xs:
        raise Bad(3, hint="none")
    first, *rest = xs
    return first if not rest else err(*rest) + first


def main() -> None:
    shapes: list[Shape] = [Sq(), Ci()]
    for s in shapes:
        print(s.draw(), s.draw("a", "b"), s.draw("x", size=2), s.draw(*["q", "r"]))
    t = (5, 6)
    d = D(*t)
    print(d.a, d.b, Reg.make(1, 2), Reg().make(*[1, 2, 3], k=2))
    try:
        print(err(1, 2, 3), err())
    except Bad as e:
        print(e, e.hint)
    ds = [D(1, 2), D(3)]
    print(tot(*ds), tot(), tot(D(9), *ds))
    match t:
        case (a, *b):
            print(a, *b)


def tot(*ds: D) -> int:
    n = 0
    for d in ds:
        n += d.a
    return n


main()
