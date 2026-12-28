"""C657: a for target read in the loop's else, in `c = 9 - c`, and after an exception in the loop."""


def in_else(n: int) -> None:
    d = 2
    try:
        d = 3
        if n > 5:
            raise ValueError("x")
    except ValueError:
        d = 4
    for d in range(n % 4):
        print("in", d)
    else:
        print(d)
        try:
            print(d)
        except Exception:
            print(d)


def f2(n: int) -> None:
    d = 2
    for d in range(n):
        for d in range(5, 7):
            pass
        else:
            print("e", d)
        print("o", d)


def f3(n: int) -> None:
    d = 7
    for d in range(n):
        for i in range(2):
            for d in range(3, 5):
                pass
            print(i, d)
        for d in range(8, 9):
            print(d)
        else:
            print(d)


in_else(3)
in_else(8)
f2(2)
f3(2)


def rebound(n: int) -> None:
    c = 5
    for c in range(2):
        c -= n + 1
    print(c)
    for c in range(3):
        c = c * 2
        print(c)
    print(c)


rebound(0)


def in_try(n: int) -> int:
    d = 1
    try:
        for d in [n, 7]:
            if d == 7:
                raise ValueError("v")
    except ValueError:
        print("caught")
    print(d)
    c = 9
    for c in range(2):
        c -= n + 1
    a = n
    c = c
    try:
        print(a)
        if n > 0:
            raise ValueError("v")
    except ValueError:
        print(n, c)
    return d


print(in_try(3), in_try(0))


def pair(n: int) -> int:
    a, b = 1, 2
    for i, x in enumerate([5, 6]):
        i = 10 - i
        x += 1
    i = 100 - i
    try:
        a, b = b + n, a
        for a, y in [(n, 3), (n + 1, 4)]:
            if n > 1:
                raise ValueError("v")
    except ValueError:
        print("caught", a, b)
    print(i, x)
    return a


print(pair(0), pair(5))
