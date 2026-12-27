"""C446: *args and `*` at module level and in a comprehension."""

data = [3, 4]


def hyp(a: int, b: int, /, *, scale: float = 1.0) -> float:
    return (a * a + b * b) ** 0.5 * scale


print(hyp(*data), hyp(*data, scale=2.0))


def log(level: str, *parts: str, times: int = 1) -> None:
    for _ in range(times):
        print(level, *parts)


log("info", "a", "b", times=2)
log("x")


def order(*, a: int, b: int = 1) -> int:
    return a - b


print(order(b=2, a=1), order(a=5))
rows = [(1, 2), (3, 4)]
print([hyp(*r) > 3 for r in rows])
