"""C651: paths that always bind a variable: loops that run, exits, match, any() with :=."""

import sys
from typing import NoReturn


def die(s: str) -> NoReturn:
    raise ValueError(s)


def fine(n: int, s: str) -> int:
    while True:
        k = n
        n -= 1
        if n < 3:
            break
    for i in range(3):
        j = i
    for q in [1, 2]:
        r = q
        if q > 5:
            continue
    try:
        v = int(s)
    except ValueError:
        return -1
    if n > 100:
        w = 1
    elif n > 50:
        w = 2
    else:
        w = 3
    if s == "no":
        die(s)
    else:
        z = 1
    if len(s) > 50:
        sys.exit(1)
    else:
        y = 2
    try:
        a = 1
    finally:
        b = 2
    match (n, s):
        case (1, t):
            c = 1
        case (u, _):
            c = u
    if (m := n * 2) > 1 and (o := m + 1) > 2:
        print(o)
    while (p := n) > 0:
        n -= 1
    print(any((hit := x) > 1 for x in [1, 2, 3]))
    if any((hit2 := x) > 1 for x in [1, 2, 3]):
        print(hit2)
    return k + j + r + v + w + z + y + a + b + c + m + p + i + q


print(fine(5, "4"), fine(2, "z"))
