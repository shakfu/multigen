"""C652: module variables that a loop or `if` may not bind."""

import sys


class Node:
    def __init__(self, v: int) -> None:
        self.v = v


def f(n: int) -> int:
    first = True
    prev: int
    for i in range(n):
        if first:
            first = False
        else:
            print(prev)
        prev = i * 2
    if n > 1:
        node = Node(n)
        node.v += 1
    if n > 2:
        print(node.v, prev)
    return node.v


print(f(3))
for arg in sys.argv:
    last = 1
print(last)
if len(sys.argv) > 5:
    y = 1
try:
    print(y)
except NameError as e:
    print("caught", e)
print(f(0))


"""Module level: a loop that does not run, an `if` that is false."""
xs: list[int] = []
for x in xs:
    print(x)
try:
    print(x)
except NameError as e:
    print(e)
if len(xs) > 3:
    big = "big"
try:
    print(big.upper())
except NameError as e:
    print(e)
xs.append(4)
for x in xs:
    big = str(x)
print(x, big)
for y in xs[1:]:
    pass
print(y)
