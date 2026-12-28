"""C705: REFUSED: assigning to a slice of a deque, where Python raises TypeError."""

from collections import deque

d: deque[int] = deque([1, 2])
try:
    d[:1] = [3]
except TypeError:
    print("TypeError")
