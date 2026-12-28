"""C673: each way in which `f(**d)` raises TypeError, or not."""


def f(a: int, b: int = 2) -> int:
    return a * 10 + b


def g(a: int, **kw: int) -> int:
    return a + sum(kw.values())


def side(s: str, n: int) -> int:
    print(s)
    return n


def tries(d: dict[str, int]) -> None:
    try:
        print(f(**d))
    except TypeError:
        print("f: TypeError", d)
    try:
        print(f(1, **d))
    except TypeError:
        print("f1: TypeError", d)
    try:
        print(g(1, **d))
    except TypeError:
        print("g1: TypeError", d)
    try:
        print(g(1, z=5, **d))
    except TypeError:
        print("g2: TypeError", d)
    try:
        print(g(**d))
    except TypeError:
        print("g3: TypeError", d)
    try:
        print(f(side("one", 1), **{**d, "b": side("two", 2)}))
    except TypeError:
        print("f3: TypeError", d)


tries({})
tries({"a": 1})
tries({"b": 1})
tries({"a": 1, "b": 3})
tries({"a": 1, "z": 3})
tries({"z": 3})
tries({"b": 3, "z": 3, "y": 1})
