"""C644: a variable without an annotation holds one function after another."""


def inc(n: int) -> int:
    return n + 1


def dec(n: int) -> int:
    return n - 1


def main(up: bool) -> None:
    if up:
        f = inc
    else:
        f = dec
    print(f(1))
    f = dec
    for g in [inc, dec]:
        f = g
        print(f(5))
    f = lambda v: v * 3
    print(f(5))
    h = None if up else inc
    print(h is None)


main(True)
main(False)
g = inc
print(g(1))
g = dec
print(g(1))
