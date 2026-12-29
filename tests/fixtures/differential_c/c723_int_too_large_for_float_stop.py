import math


def f(x: float) -> float:
    return math.sqrt(x * x)


n = 3**20
print(f(3), "ok")
print(f(n))
