"""C649: a read of a local with no value, for each type and place, raises UnboundLocalError."""


def f(n: int, m: int) -> str:
    if n > 0:
        v = n
        s = "t" * n
        xs = [n]
        d = {"k": n}
        t = (n, "p")
        x = n / 2
    ok = n > 0
    if ok and v > 1:
        print("v", v)
    if not ok or s == "t":
        print("s")
    if m == 1:
        return s + "!"
    if m == 2:
        xs.append(4)
        return str(xs)
    if m == 3:
        d["z"] = 1
        return str(d)
    if m == 4:
        return str(t[0]) + t[1]
    if m == 5:
        print(g(), x)
    if m == 6:
        print(g(), xs, len(xs))
    if m == 7:
        print(g(), s, d["k"], t)
    if m == 8:
        return "a" if n == 5 else s
    if m == 9:
        return str([v + i for i in range(3)]) + str(sum(xs[0] for i in range(n)))
    if m == 10:
        print(1 < m < v)
    if m == 11:
        for y in xs:
            print(y)
        while v < 3:
            v += 1
        return str(v)
    if m == 12:
        v += g()
    if m == 13:
        xs[0] = g()
        d["k"] += 1
        return str(xs) + str(d)
    return "end"


def g() -> int:
    print("g")
    return 7


for n in range(3):
    for m in range(14):
        try:
            print(n, m, f(n, m))
        except UnboundLocalError as e:
            print(n, m, "unbound", e)
