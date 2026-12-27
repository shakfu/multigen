"""C449: refused: a list after `*` for a parameter with a default."""


def f(a: int, b: int = 2) -> int:
    return a + b


xs = [1]
print(f(*xs))
