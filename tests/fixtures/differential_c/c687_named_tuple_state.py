"""C687: module variables that hold NamedTuples, replaced in a function."""

from typing import NamedTuple


class A(NamedTuple):
    x: int
    y: int = 2


LAST = A(0)
SEEN: dict[int, A] = {}


def put(n: int) -> A:
    global LAST
    LAST = LAST._replace(x=LAST.x + n)
    SEEN[n] = LAST
    return LAST


print(put(1), put(5), LAST, SEEN, LAST[0] - LAST[1], put(2)[0], -put(1).y)
