"""C26: a loop over a set is accepted when its result does not depend on iteration order.

C does not reproduce CPython's set order, so other set loops are refused (c27).
"""


def main() -> int:
    s: set[int] = {40, 3, 17, 1000, 2, 9}
    n: int = 0
    t: int = 0
    odd: set[int] = set()
    for x in s:
        n += 1
        t = t + x * 2
        if x % 2 == 1:
            odd.add(x)
    print(n, t, len(odd), 17 in odd, 40 in odd)
    return 0


if __name__ == "__main__":
    main()
