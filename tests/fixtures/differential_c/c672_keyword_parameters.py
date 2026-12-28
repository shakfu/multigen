"""C672: `**kwargs` of functions, methods and constructors, and `**d` in calls of them."""

from dataclasses import dataclass
from typing import Optional


@dataclass
class P:
    x: int
    y: int = 7


class Shape:
    def __init__(self, name: str, **attrs: str) -> None:
        self.name = name
        self.attrs = attrs

    def tag(self, inner: str = "", **extra: str) -> str:
        merged = {**self.attrs, **extra}
        return f"<{self.name}{''.join(f' {k}={v!r}' for k, v in merged.items())}>{inner}"


class Square(Shape):
    def __init__(self, side: int, **attrs: str) -> None:
        super().__init__("square", **attrs)
        self.side = side


class Plain(Shape):
    pass


def show(*args: int, sep: str = "-", **opts: int) -> None:
    print(sep.join(str(a) for a in args), sorted(opts.items()), len(opts))


def outer(n: int, **opts: int) -> None:
    show(n, n + 1, **opts)
    show(**opts)


def kwonly(*, a: int, b: int = 5) -> int:
    return a - b


def opt(a: int, note: Optional[str] = None) -> str:
    return f"{a} {note}"


def nullable(**v: Optional[int]) -> int:
    return sum(x for x in v.values() if x is not None)


def lists(**rows: list[int]) -> dict[str, list[int]]:
    rows["new"] = [0]
    return rows


def make(n: int) -> dict[str, int]:
    print("make", n)
    return {"x": n, "y": n + 1}


def double(double: int, int_: int = 1, **register: int) -> int:
    return double * int_ + len(register)


s = Shape("div", id="a", cls="b")
print(s.tag(), s.tag("hi", id="z", role="r"), s.attrs)
q = Square(3, color="red")
print(q.tag(), q.side, Plain("p", k="v").tag())
show(1, 2, 3)
show(1, 2, sep="+", x=1, y=2)
outer(5, a=1, b=2)
outer(5)
d = {"a": 9, "b": 4}
print(kwonly(**d), kwonly(b=1, **{"a": 3}), kwonly(a=1))
print(opt(1), opt(1, note="n"), opt(**{"a": 3}))
print(nullable(a=1, b=None, c=5))
base = [1, 2]
got = lists(r=base)
base.append(3)
print(got)
p = P(**make(3))
print(p, P(**{"x": 5}), P(1, **{"y": 2}))
print(double(**{"double": 4}), double(2, int_=3, auto=1, char=2))
opts = {"double": 3, "int_": 2, "volatile": 1}
print(double(**opts), opts)
