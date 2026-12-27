"""C437: match: tuples, a tuple of subjects, and optional parts."""


def fizz(n: int) -> str:
    match n % 3, n % 5:
        case (0, 0):
            return "FizzBuzz"
        case (0, _):
            return "Fizz"
        case (_, 0):
            return "Buzz"
        case _:
            return str(n)


def where(p: tuple[int, int]) -> str:
    match p:
        case (0, 0):
            return "origin"
        case (0, y):
            return f"y={y}"
        case (x, 0):
            return f"x={x}"
        case (x, y) if x == y:
            return f"diagonal {x}"
        case (x, y):
            return f"{x},{y}"


def swap(a: int, b: int) -> int:
    match a, b:
        case (b, a) if b > a:
            return b * 10 + a
        case both:
            print(both)
    return a


def maybe(p: tuple[int, str] | None) -> str:
    match p:
        case None:
            return "none"
        case (1, s):
            return s
        case (n, _):
            return str(n)


for i in range(1, 16):
    print(fizz(i), end=" ")
print()
print(where((0, 0)), where((0, 4)), where((4, 0)), where((3, 3)), where((1, 2)))
print(swap(3, 1), swap(1, 3))
print(maybe(None), maybe((1, "one")), maybe((2, "two")))


def f(t: tuple[int, int, int]) -> int:
    match t:
        case (1, *rest):
            return sum(rest)
        case (*_, 9):
            return 9
        case (a, *_):
            return a


print(f((1, 2, 3)), f((2, 2, 9)), f((4, 4, 4)))


def g(b: bool | None, xs: list[int] | None) -> int:
    match b, xs:
        case (True, [x]):
            return x
        case (False, None):
            return 0
        case (None, _):
            return 2
        case _:
            return 3


print(g(True, [4]), g(False, None), g(None, [1]), g(True, None))
