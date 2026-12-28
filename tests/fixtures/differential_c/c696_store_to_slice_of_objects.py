from enum import Enum


class Color(Enum):
    RED = 1
    BLUE = 2


class Shape:
    def __init__(self, n: int) -> None:
        self.n: int = n


class Box(Shape):
    pass


def main() -> None:
    a: list[int | None] = [1, None]
    a[:1] = [None, 3]
    a[1:1] = [4]
    a[-1:] = [n if n > 1 else None for n in range(3)]
    print(a)
    b: list[str | None] = ["a"]
    b[1:] = [None, "b"]
    print(b)
    shapes: list[Shape] = [Shape(1)]
    shapes[:0] = [Box(2), Shape(3)]
    boxes: list[Box] = [Box(7)]
    shapes[1:2] = [x for x in boxes]
    print([s.n for s in shapes])
    colors: list[Color] = [Color.RED]
    colors[1:] = [Color.BLUE, Color.RED]
    print(colors)
    pairs: list[tuple[int, int | None]] = [(1, 2)]
    pairs[:0] = [(3, None)]
    print(pairs)
    dicts: list[dict[str, int]] = [{"a": 1}]
    dicts[1:] = [{"b": 2}, {}]
    dicts[:1] = [{}]
    print(dicts)
    deep: list[list[list[int]]] = [[[1]]]
    deep[0][0:0] = [[], [2]]
    print(deep)


if __name__ == "__main__":
    main()
