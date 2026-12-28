"""C688: REFUSED: every instance would share one default list."""

from typing import NamedTuple


class A(NamedTuple):
    x: list[int] = []


print(A().x)
