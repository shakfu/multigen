"""C106: a function or method that mutates an instance argument changes the caller's instance."""


class Vec:
    def __init__(self, x: int, y: int) -> None:
        self.x = x
        self.y = y

    def shift(self, d: int) -> None:
        self.x += d
        self.y += d

    def norm1(self) -> int:
        return abs(self.x) + abs(self.y)


class Body:
    def __init__(self, x: int) -> None:
        self.pos = Vec(x, x)
        self.hits = 0

    def push(self, other: Vec) -> None:
        other.shift(self.pos.x)
        self.hits += 1

    def drift(self) -> None:
        self.pos.shift(1)


def reset(v: Vec) -> None:
    v.x = 0


def reset_twice(v: Vec, w: Vec) -> None:
    reset(v)
    w.shift(10)


def risky(v: Vec, n: int) -> None:
    v.shift(n)
    if n > 2:
        raise ValueError("n")
    v.shift(100)


def main() -> int:
    a: Vec = Vec(3, 4)
    reset(a)
    print(a.x, a.y)
    b: Vec = Vec(1, 1)
    reset_twice(a, b)
    print(a.x, b.x, b.y)
    body: Body = Body(5)
    body.push(a)
    body.drift()
    print(a.x, a.y, body.hits, body.pos.x, body.pos.norm1())
    try:
        risky(a, 3)
    except ValueError:
        print("caught", a.x)
    risky(b, 1)
    print(b.x)
    return 0


if __name__ == "__main__":
    main()
