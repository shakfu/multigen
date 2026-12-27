"""C438: match: classes, positional and keyword attributes, nesting and None."""

from __future__ import annotations

from dataclasses import dataclass, field


@dataclass
class Expr:
    pass


@dataclass
class Num(Expr):
    value: int


@dataclass
class Neg(Expr):
    inner: Expr


@dataclass
class Bin(Expr):
    op: str
    left: Expr
    right: Expr


def ev(e: Expr) -> int:
    match e:
        case Num(v):
            return v
        case Neg(Num(0)):
            return 0
        case Neg(inner=x):
            return -ev(x)
        case Bin("+", a, b):
            return ev(a) + ev(b)
        case Bin("*", Num(0), _) | Bin("*", _, Num(0)):
            print("zero")
            return 0
        case Bin("*", a, b):
            return ev(a) * ev(b)
        case Bin(op=o):
            raise ValueError(f"bad operator {o}")
    raise TypeError("no expression")


def simplify(e: Expr) -> Expr:
    match e:
        case Bin("+", Num(0), x) | Bin("+", x, Num(0)):
            return simplify(x)
        case Bin(op, l, r):
            return Bin(op, simplify(l), simplify(r))
        case Neg(Neg(x)):
            return simplify(x)
        case Num() as n if n.value < 0:
            return Neg(Num(-n.value))
        case _:
            return e


def show(e: Expr) -> str:
    match e:
        case Num():
            return str(e.value)
        case Neg():
            return "-" + show(e.inner)
        case Bin():
            return f"({show(e.left)} {e.op} {show(e.right)})"
        case _:
            return "?"


class Point:
    __match_args__ = ("x", "y")

    def __init__(self, x: float, y: float) -> None:
        self.x = x
        self.y = y


def quad(p: Point | None) -> str:
    match p:
        case Point(0, 0):
            return "origin"
        case Point(x, y) if x > 0 and y > 0:
            return f"first {x} {y}"
        case Point(x=x):
            return f"x {x}"
        case None:
            return "none"
    return "never"


t = Bin("+", Num(0), Bin("*", Num(3), Neg(Neg(Num(4)))))
print(ev(t), show(t), show(simplify(t)))
print(ev(Bin("*", Num(5), Num(0))), ev(Neg(Num(0))), show(simplify(Num(-3))))
try:
    ev(Bin("/", Num(1), Num(2)))
except ValueError as err:
    print(err)
print(quad(Point(0.0, 0.0)), quad(Point(1.0, 2.0)), quad(Point(-1.0, 2.0)), quad(None))
