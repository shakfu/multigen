"""C298: tuples built, compared, printed, returned and shared."""


def pair(n: int) -> tuple[int, str]:
    return (n, str(n * 2))


def swap(p: tuple[int, str]) -> tuple[str, int]:
    a, b = p
    return (b, a)


def case_ann() -> None:
    t: tuple[int, str] = pair(4)
    print(t)
    print(swap(t), t[0], t[-1], len(t))
    s = swap(pair(7))
    print(s, s == ("14", 7), s != ("14", 7), s < ("2", 0))
    x, y = swap(pair(1))
    print(x, y, f"{t} and {s}", str(t))


def stats(xs: list[int]) -> tuple[list[int], tuple[int, float]]:
    return (xs, (sum(xs), sum(xs) / len(xs)))


def case_nested() -> None:
    a, (b, c) = stats([1, 2, 3])
    print(a, b, c)
    t = stats([4, 5])
    print(t, t[1][0], t[0][1])
    t[0].append(9)
    print(t)
    one: tuple[int] = (5,)
    print(one, (1, 2.5, True, "q"))
    tt = ((1, 2), (3, 4))
    print(tt, tt[1][0], tt == ((1, 2), (3, 4)), tt < ((1, 3), (0, 0)))


def case_cond() -> None:
    n = 3
    t = (1, 2) if n > 2 else (3, 4)
    print(t)
    t = (n, n) if n > 5 else t
    print(t, t == (1, 2) and n == 3, not t == (1, 2))
    if t:
        print("truthy")
    while t[0] < 4:
        t = (t[0] + 1, t[1] * 2)
    print(t)
    print(bool(t))


def area(p: tuple[int, int], scale: tuple[int, int] = (1, 1)) -> int:
    w, h = p
    return w * h * scale[0] * scale[1]


def first(ps: list[tuple[int, int]]) -> tuple[int, int]:
    return ps[0]


def case_params() -> None:
    print(area((2, 3)), area((2, 3), (2, 2)), area(scale=(1, 5), p=(1, 1)))
    print(first([(8, 9), (1, 1)]), area(first([(2, 2)])))
    f = first([(8, 9)])
    print(f[0])


def case_compare() -> None:
    print((1, 2) < (1, 3), (1, "a") >= (1, "a"), (2.5, 1) > (2.5, 0), (1, 2) == (1, 2), (1, 2) <= (1, 1))
    a = (1, "x")
    b = (1, "y")
    print(a < b, a <= b, a > b, a >= b, a == b, a != b, max(a, b), min(a, b))
    print((True, False) < (True, True))
    print(max((1, 2), (0, 9)), min((1, 2), (1, 1), (3, 3)))


def case_alias() -> None:
    xs = [1, 2]
    t = (xs, 5)
    xs.append(3)
    print(t, t[0] == [1, 2, 3])
    ys, n = t
    ys.append(n)
    print(xs, t[0])
    pairs = [(xs, 1), (ys, 2)]
    pairs[0][0].append(0)
    print(pairs)


def case_strs2() -> None:
    words = ["pear", "fig", "apple"]
    pairs = [(len(w), w) for w in words]
    pairs.sort()
    print(pairs)
    print([w for _, w in sorted(pairs, reverse=True)])
    counts: dict[str, int] = {}
    for w in "a b a c b a".split():
        counts[w] = counts.get(w, 0) + 1
    ranked = sorted(counts.items(), key=lambda kv: (-kv[1], kv[0]))
    for i, (w, c) in enumerate(ranked, start=1):
        print(f"{i}. {w}: {c}")
    print(ranked[:2])
    best, n = max(counts.items(), key=lambda kv: kv[1])
    print(best, n)


def main() -> None:
    case_ann()
    case_nested()
    case_cond()
    case_params()
    case_compare()
    case_alias()
    case_strs2()


if __name__ == "__main__":
    main()
