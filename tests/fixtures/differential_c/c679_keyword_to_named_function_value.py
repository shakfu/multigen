"""C679: REFUSED: a keyword argument to a function value whose function takes `**kwargs`."""


def f(**kw: int) -> None:
    print(kw)


g = f
g(x=1)
