"""C689: REFUSED: a NamedTuple that replaces a method of tuple."""

from typing import NamedTuple


class A(NamedTuple):
    x: int

    def __len__(self) -> int:
        return 5


print(len(A(1)))
