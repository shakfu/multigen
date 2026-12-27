"""C367: properties, setters, abstract properties, and one overridden by a class attribute."""

from abc import ABC, abstractmethod


class Shape(ABC):
    @property
    @abstractmethod
    def area(self) -> float: ...

    @property
    def label(self) -> str:
        return f"{self.kind}:{self.area:.1f}"

    kind = "shape"


class Sq(Shape):
    kind = "sq"

    def __init__(self, s: float) -> None:
        self.side = s

    @property
    def area(self) -> float:
        return self.side**2

    @property
    def side(self) -> float:
        return self._side

    @side.setter
    def side(self, v: float) -> None:
        print("set", v)
        self._side = v


class Unit(Shape):
    area = 1.0


class Holder:
    def __init__(self) -> None:
        self.shapes: list[Shape] = []
        self._cache: list[int] = [1]
        self.area = 5

    @property
    def items(self) -> list[int]:
        return self._cache

    @property
    def first(self) -> Shape:
        return self.shapes[0]


def main() -> None:
    s = Sq(2.0)
    s.side = 3.0
    s.side += 1.0
    xs: list[Shape] = [s, Unit()]
    print([x.area for x in xs], [x.label for x in xs], sum(x.area for x in xs), max(xs, key=lambda x: x.area).label)
    h = Holder()
    h.shapes.append(s)
    h.items.append(4)
    print(h.items, len(h.items), h.first.area, h.area, h.first.label.upper())
    for x in h.shapes:
        print(x.area)
        if x.area > 3.0 and isinstance(x, Sq):
            print(x.side)


if __name__ == "__main__":
    main()
