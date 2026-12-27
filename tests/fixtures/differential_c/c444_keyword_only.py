"""C444: keyword-only and positional-only parameters, *args in functions, constructors and methods."""


def f(a: int, *, b: int = 2, c: str) -> str:
    return f"{a} {b} {c}"


class A:
    def __init__(self, x: int, *, y: int = 3) -> None:
        self.x = x + y

    def m(self, *, k: int) -> int:
        return self.x * k


def g(a: int, /, b: int) -> int:
    return a - b


print(f(1, c="x"), f(1, c="y", b=5), A(1, y=1).m(k=2), A(1).m(k=3), g(5, b=2))
