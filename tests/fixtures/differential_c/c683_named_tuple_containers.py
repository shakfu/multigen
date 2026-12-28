"""C683: dict, set and list operations on NamedTuples."""

from typing import NamedTuple


class A(NamedTuple):
    x: int


a = A(1)
print({a: 1, A(2): 3}, [a] + [A(3)], a in {a: 1})
xs = [A(2), a]
xs.sort()
xs.remove(A(1))
print(xs, xs.index(A(2)), xs.count(A(5)), xs == [A(2)], sorted(xs, reverse=True), not a)
