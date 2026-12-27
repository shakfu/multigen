"""C326: set operators, copy() and reversed() on containers of tuples and optional values."""


def key(n: int) -> tuple[int, str]:
    return (n, str(n))


def main() -> None:
    a = {(1, "a"), (2, "b")}
    b = {(2, "b"), (3, "c")}
    print(sorted(a | b), sorted(a & b), sorted(a - b), sorted(a ^ b))
    a |= {(9, "z")}
    a.update([(5, "q"), key(6)])
    print(sorted(a), a == b, b <= a, (9, "z") in a | b)
    a -= b
    a &= {(9, "z"), key(6)}
    a ^= b
    c = a.copy()
    a.clear()
    print(sorted(c))
    ps = [(1, 2), (3, 4)]
    qs = ps.copy()
    qs.append((5, 6))
    print(qs, list(reversed(qs)))
    x: list[int | None] = [1, None]
    y = x.copy()
    y.append(3)
    print(y, list(reversed(y)))
    for z in reversed(y):
        if z is not None:
            print(z)
    d = {(1, 2): [1]}
    e = d.copy()
    e[(1, 2)].append(4)
    print(d)
    for i, (p, q) in enumerate(reversed(ps)):
        print(i, p, q)
    for m, n in zip(reversed(ps), [1, 2]):
        print(m, n)
    print([(p, i) for i, p in enumerate(reversed([4, 5]))], sorted((u & v) for u, v in zip([1, 2], [3, 4])))


if __name__ == "__main__":
    main()
