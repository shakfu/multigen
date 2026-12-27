"""C448: refused: *args printed, which shows a tuple."""


def f(*xs: int) -> None:
    print(xs)


f(1, 2)
