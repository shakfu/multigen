"""C303: exceptions raised while tuples are built, unpacked or looked up."""


def f(n: int) -> list[int]:
    return [i for i in range(n)]


def case_errs() -> None:
    for n in range(3):
        try:
            a, b = f(n)
            print(a, b)
        except ValueError as e:
            print("err", e)
    d: dict[str, tuple[int, int]] = {}
    try:
        t = d.get("q")
        x, y = t
        print(x)
    except TypeError as e:
        print(e)
    try:
        print(d.get("q")[0])
    except TypeError as e:
        print(e)
    try:
        print(d["q"])
    except KeyError as e:
        print("key", e)


def divmod2(a: int, b: int) -> tuple[int, int]:
    if b == 0:
        raise ValueError("zero")
    return (a // b, a % b)


def fold(xs: list[int]) -> tuple[int, int, float]:
    lo, hi = (xs[0], xs[0])
    for x in xs:
        lo, hi = (min(lo, x), max(hi, x))
    return (lo, hi, (lo + hi) / 2)


def case_global_ret() -> None:
    print(divmod2(7, -2))
    q, r = divmod2(17, 5)
    print(q, r, fold([4, 1, 9]), fold([2])[2], divmod2(9, 4)[1])
    try:
        q, r = divmod2(1, 0)
    except ValueError as e:
        print(e, q, r)


class Box:
    def __init__(self, n: int) -> None:
        self.n: int = n


def make(n: int) -> tuple[Box, list[int], str]:
    return (Box(n), [n, n + 1], "s" + str(n))


def risky(n: int) -> tuple[Box, list[int]]:
    t = (Box(n), [n])
    if n % 2 == 1:
        raise ValueError("odd")
    return t


def case_leaks() -> None:
    total = 0
    for i in range(6):
        b, xs, s = make(i)
        xs.append(9)
        total += b.n + len(xs) + len(s)
        try:
            b, xs = risky(i)
            total += b.n
        except ValueError as e:
            print(e, b.n, xs)
    print(total)
    keep = [make(i) for i in range(3)]
    b, xs, s = keep[1]
    keep = []
    print(b.n, xs, s)
    d = {"a": make(5)}
    b2, xs2, s2 = d.pop("a")
    print(b2.n, xs2, s2, len(d))


def bad(n: int) -> int:
    if n == 2:
        raise ValueError("two")
    return n


def case_throw() -> None:
    s: set[tuple[int, str]] = set()
    d: dict[tuple[int, str], tuple[int, int]] = {}
    for i in range(4):
        try:
            s.add((bad(i), "v" + str(i)))
            d[i, "q" + str(i)] = (i, bad(i + 1))
        except ValueError as e:
            print(e, len(s), len(d))
    print(sorted(s), d)
    try:
        z = {(bad(i), str(i)) for i in range(4)}
    except ValueError as e:
        print("z", e)
    try:
        y = {(i, str(i)): bad(i) for i in range(4)}
    except ValueError as e:
        print("y", e)
    try:
        x = [(bad(i), str(i)) for i in range(4)]
    except ValueError as e:
        print("x", e)


def main() -> None:
    case_errs()
    case_global_ret()
    case_leaks()
    case_throw()


if __name__ == "__main__":
    main()
