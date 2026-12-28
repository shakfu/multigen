"""C450: `**` in a call."""


def f(a: int) -> None:
    print(a)


d = {"a": 1}
f(**d)
