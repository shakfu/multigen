"""C735: sys.setrecursionlimit() allows a deeper recursion, or a shallower one."""

import sys


def down(n: int) -> int:
    if n == 0:
        return 0
    return 1 + down(n - 1)


def collatz(n: int, seen: dict[int, int]) -> int:
    if n in seen:
        return seen[n]
    seen[n] = 1 + collatz(n // 2 if n % 2 == 0 else 3 * n + 1, seen)
    return seen[n]


def first(argc: int) -> int:
    print(down(200000))
    return argc


sys.setrecursionlimit(5000)
print(sys.getrecursionlimit())
print(down(3000))
try:
    print(down(6000))
except RecursionError as e:
    print(e)
sys.setrecursionlimit(10**6)
print(first(3))
print(collatz(27, {1: 0}))
try:
    sys.setrecursionlimit(0)
except ValueError as e:
    print(e)
sys.setrecursionlimit(50)
try:
    down(60)
except RecursionError:
    print("fifty")
print(down(40))
