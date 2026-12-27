"""C330: a list of a base class holds its subclasses, and each call reaches the instance's own method."""


class Shape:
    def __init__(self, name: str) -> None:
        self.name: str = name

    def area(self) -> float:
        return 0.0

    def describe(self) -> str:
        return f"{self.name}: {self.area():.2f}"


class Circle(Shape):
    def __init__(self, r: float) -> None:
        super().__init__("circle")
        self.r: float = r

    def area(self) -> float:
        return 3.14 * self.r * self.r


class Square(Shape):
    def __init__(self, s: float) -> None:
        super().__init__("square")
        self.s: float = s

    def area(self) -> float:
        return self.s * self.s


def total(shapes: list[Shape]) -> float:
    t: float = 0.0
    for s in shapes:
        t += s.area()
    return t


def main() -> None:
    shapes: list[Shape] = [Circle(1.0), Square(2.0), Shape("none")]
    shapes.append(Square(3.0))
    for s in shapes:
        print(s.describe())
        if isinstance(s, Circle):
            print("r", s.r)
        elif isinstance(s, Square):
            print("s", s.s)
    print(total(shapes))
    c = Circle(2.0)
    print(c.name, c.area(), c.describe())


if __name__ == "__main__":
    main()
