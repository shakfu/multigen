"""C510: __float__, __int__, __abs__, __truediv__, __pow__, __invert__ and the other number methods."""


class Temp:
    def __init__(self, d: float) -> None:
        self.d = d

    def __float__(self) -> float:
        return self.d

    def __int__(self) -> int:
        return int(self.d)

    def __abs__(self) -> "Temp":
        return Temp(abs(self.d))

    def __truediv__(self, k: float) -> "Temp":
        return Temp(self.d / k)

    def __floordiv__(self, k: int) -> int:
        return int(self.d) // k

    def __mod__(self, k: int) -> int:
        return int(self.d) % k

    def __pow__(self, k: int) -> float:
        return self.d**k

    def __invert__(self) -> bool:
        return self.d == 0.0

    def __pos__(self) -> "Temp":
        return self

    def __and__(self, o: "Temp") -> bool:
        return self.d > 0 and o.d > 0

    def __or__(self, o: "Temp") -> bool:
        return self.d > 0 or o.d > 0

    def __xor__(self, o: "Temp") -> bool:
        return (self.d > 0) != (o.d > 0)

    def __rshift__(self, n: int) -> str:
        return ">" * n + str(self.d)

    def __ge__(self, o: "Temp") -> bool:
        return self.d >= o.d

    def __str__(self) -> str:
        return f"{self.d:.1f}C"


def main() -> None:
    t = Temp(-7.5)
    print(float(t), int(t), abs(t), t / 2.0, t // 2, t % 4, t**2, ~t, +t)
    print(t & t, t | Temp(1.0), t ^ Temp(1.0), t >> 3, t >= Temp(-8.0), t <= Temp(-8.0))
    t /= 2.5
    print(t, f"{abs(t)}|{str(t):>8}|")
    try:
        print(t / (t.d + 3.0))
    except ZeroDivisionError:
        print("zero")


if __name__ == "__main__":
    main()
