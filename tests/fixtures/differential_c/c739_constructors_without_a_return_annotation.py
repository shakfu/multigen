"""`__init__` without `-> None`: alone, in a class with a base, with a default, a bare return and an exception."""


class Shape:
    def __init__(self, name: str = "shape"):
        self.name = name


class Square(Shape):
    def __init__(self, side: int):
        super().__init__("square")
        self.side = side
        if side == 0:
            return
        if side < 0:
            raise ValueError(f"side {side}")
        self.side = side * 10


class Counter:
    def __init__(self):
        self.counts: dict[str, int] = {}

    def add(self, shape: Shape) -> int:
        self.counts[shape.name] = self.counts.get(shape.name, 0) + 1
        return self.counts[shape.name]


def main() -> None:
    counter = Counter()
    print(counter.add(Shape()), counter.add(Square(0)), counter.add(Square(2)))
    print(Square(0).side, Square(2).side, counter.counts)
    try:
        Square(-1)
    except ValueError as e:
        print(e)


if __name__ == "__main__":
    main()
