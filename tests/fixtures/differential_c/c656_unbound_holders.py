"""C656: unbound containers, instances, tuples and closures."""

from typing import Callable, Optional


class P:
    def __init__(self, n: int) -> None:
        self.n = n


def get(kind: int) -> str:
    if kind == 1:
        a = {"k": [1, 2]}
    elif kind == 2:
        b = P(5)
    elif kind == 3:
        c = (1, "x")
    elif kind == 4:
        d = 2.5
    elif kind == 5:
        e: Optional[P] = None
    elif kind == 6:
        f = {1, 2}
    try:
        if kind < 2:
            return str(a["k"][1])
        if kind < 3:
            return str(b.n)
        if kind < 4:
            return c[1]
        if kind < 5:
            return f"{d:.2f}"
        if kind < 6:
            return "none" if e is None else str(e.n)
        return str(len(f))
    except UnboundLocalError as err:
        return str(err)


def later(n: int) -> int:
    def show() -> int:
        return total + 1

    if n > 0:
        total = n
    return show()


def acc(xs: list[int]) -> int:
    for x in xs:
        if x > 0:
            if x < 10:
                best = x
            else:
                best = best + 1
    return best


for k in range(8):
    print(k, get(k))
print(later(3))
try:
    print(later(0))
except NameError as e2:
    print(e2)
print(acc([1, 20, 3, 40]))
try:
    print(acc([20]))
except UnboundLocalError as e3:
    print(e3)
