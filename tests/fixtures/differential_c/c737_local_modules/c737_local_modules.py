"""C737: a program with modules and a package beside it, which share names."""

import math
import sys

import helper
import settings as cfg
from shapes import Square, area_of
from shapes.circle import Circle, unit as unit_circle
import shapes.circle
from tools import *

print("main begins")
total = 3


def twice(n: int) -> int:
    return n * 2


def bump() -> None:
    """Change a variable of another file."""
    if cfg.verbose:
        cfg.level += 1
    cfg.verbose = True


def main() -> None:
    limit = 4
    print(helper.twice(5), twice(5), limit, helper.limit)
    print(f"{helper.twice(2)} {helper.NAME!r} {cfg.level:>3} {total}")
    bump()
    bump()
    print(cfg.level, cfg.verbose, cfg.shown())
    s = Square(2.0)
    c: "Circle" = Circle(1.5)
    print(s, c, area_of(s), round(c.area(), 3), unit_circle().area() > math.pi - 0.1)
    print(shapes.circle.Circle(2.0), isinstance(c, Circle))
    print(tool([1, 2, 3]), PUBLIC)
    try:
        helper.check(-1)
    except helper.BadValue as e:
        print("bad", e)
    helper.table["k"] = 7
    print(helper.table, helper.read())
    print([twice(limit) for limit in range(3)], helper.main())


if __name__ == "__main__":
    main()
    print(sys.argv[1:])
