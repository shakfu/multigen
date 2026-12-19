"""C112: mutating an instance a constructor stored is refused."""


class Point:
    def __init__(self, x: int) -> None:
        self.x = x


class Box:
    def __init__(self, p: Point) -> None:
        self.p = p

    def px(self) -> int:
        return self.p.x


def main() -> int:
    p: Point = Point(1)
    b: Box = Box(p)
    p.x = 9
    print(b.px())
    return 0


if __name__ == "__main__":
    main()
