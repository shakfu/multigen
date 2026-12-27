"""C280: default values and keyword arguments of functions, methods, constructors and dataclasses."""

from dataclasses import dataclass
from typing import NamedTuple


@dataclass
class D:
    x: int
    y: int = -4
    s: str = "s"


class T(NamedTuple):
    a: int
    b: float


class C:
    def get(self, k: int, default: int = 7) -> int:
        return k + default


def loud(n: int) -> int:
    print("loud", n)
    return n


def f(register: int, b: int, c: float = -2.5, ok: bool = True) -> str:
    return f"{register} {b} {c} {ok}"


def main() -> None:
    d: D = D(1)
    e: D = D(y=2, x=1)
    t: T = T(3, 1.5)
    u: T = T(b=2.5, a=4)
    print(d.x, d.y, d.s, e.x, e.y, t.a, t.b, u.a, u.b, D(1) == D(1, -4, s="s"))
    c: C = C()
    m: dict[int, int] = {1: 2}
    print(c.get(1), c.get(1, default=2), c.get(k=5), m.get(1, 0))
    print(f(1, 2), f(b=1, register=2), f(1, ok=False, b=loud(3)), f(loud(1), b=loud(2), c=float(loud(3))))


if __name__ == "__main__":
    main()
