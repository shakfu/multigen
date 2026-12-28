"""C512: every binary and unary operator."""

from dataclasses import dataclass, field

log: list[str] = []


def tr(n: int) -> int:
    log.append(f"t{n}")
    print("tr", n)
    return n


class V:
    def __init__(self, x: int, y: int) -> None:
        self.x = x
        self.y = y

    def __add__(self, o: "V") -> "V":
        if not isinstance(o, V):
            return NotImplemented
        return V(self.x + o.x, self.y + o.y)

    def __sub__(self, o: "V") -> "V":
        if isinstance(o, V):
            return V(self.x - o.x, self.y - o.y)
        return NotImplemented

    def __mul__(self, k: int) -> "V":
        return V(self.x * k, self.y * k)

    def __rmul__(self, k: int) -> "V":
        return self * k

    def __matmul__(self, o: "V") -> int:
        return self.x * o.x + self.y * o.y

    def __truediv__(self, k: int) -> float:
        return self.x / k

    def __floordiv__(self, k: int) -> "V":
        return V(self.x // k, self.y // k)

    def __mod__(self, k: int) -> "V":
        return V(self.x % k, self.y % k)

    def __pow__(self, k: int) -> int:
        return self.x**k

    def __lshift__(self, k: int) -> int:
        return self.x << k

    def __rshift__(self, k: int) -> int:
        return self.x >> k

    def __and__(self, o: "V") -> bool:
        return self.x == o.x

    def __or__(self, o: "V") -> str:
        return f"{self.x}|{o.x}"

    def __xor__(self, o: "V") -> list[int]:
        return [self.x, o.x]

    def __neg__(self) -> "V":
        return V(-self.x, -self.y)

    def __pos__(self) -> "V":
        return self

    def __invert__(self) -> "V":
        return V(self.y, self.x)

    def __abs__(self) -> float:
        return (self.x**2 + self.y**2) ** 0.5

    def __eq__(self, o: object) -> bool:
        if not isinstance(o, V):
            return NotImplemented
        return self.x == o.x and self.y == o.y

    def __repr__(self) -> str:
        return f"V({self.x}, {self.y})"


def mk(n: int) -> V:
    print("mk", n)
    return V(n, n + 1)


def total(vs: list[V]) -> V:
    t = V(0, 0)
    for v in vs:
        t += v
    return t


def main() -> None:
    a, b = V(1, 2), V(3, 4)
    print(a + b, a - b, a * 3, 3 * a, a @ b, a / 2, b // 2, b % 2, b**3)
    print(b << 2, b >> 1, a & b, a | b, a ^ b, -a, +a, ~a, abs(b))
    c = a + b * 2 - -a
    print(c, (a + b).x, (a + b) == V(4, 6), a != b)
    print(mk(1) + mk(2), tr(2) * mk(3), mk(4) * tr(5))
    d = mk(1) + mk(2) * tr(3)
    print(d)
    print(total([a, b, c]), a)
    e = a
    e += b
    print(e, a, e is a)
    e *= 2
    e -= a
    print(e)
    xs = [a + b for _ in range(2)]
    print(xs, [v * 2 for v in xs], a + b in xs, xs.count(V(4, 6)), xs.index(a + b))
    f: V = a + b if a & a else a - b
    print(f, f"{a + b} {a + b!r} {(a | b):>5}")
    s = (a | b) + "!"
    print(s, len(a ^ b), (a ^ b)[1])
    q = -(-(-a))
    print(q)


if __name__ == "__main__":
    main()
