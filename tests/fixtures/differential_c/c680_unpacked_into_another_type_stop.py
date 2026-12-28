"""C680: the program stops if `**d` gives a parameter with a default a value of another type."""


def f(a: int = 1, name: str = "n", **kw: int) -> None:
    print(a, name, kw)


d = {"a": 1}
f(**d)
f(**{**d, "z": 3})
d["name"] = 4
f(**d)
