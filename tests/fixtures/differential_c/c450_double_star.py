"""C450: refused: `**` in a call."""


def f(a: int) -> None:
    print(a)


d = {"a": 1}
f(**d)
