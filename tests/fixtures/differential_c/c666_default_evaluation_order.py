"""C666: operands of default=, `|`, `*=` and del run once, in Python's order."""


def f(n: int) -> int:
    print("f", n)
    return n


def xs(n: int) -> list[int]:
    print("xs", n)
    return list(range(n))


def d(s: str) -> dict[str, int]:
    print("d", s)
    return {s: 1}


print(max(xs(0), default=f(1)), max(xs(3), default=f(2)))
print(f(1) + max(xs(0), default=f(5)) * f(3))
print(d("a") | d("b") | d("a"))
t = {"a": [1, 2, 3, 4]}
del t["a"][f(0) : f(2)]
print(t)
t["a"] *= f(2)
print(t)
if max(xs(2), default=f(0)) > 0 and min(xs(0), default=f(9)) == 9:
    print("ok")
i = 0
while max(xs(i), default=f(-1)) < 1:
    i += 1
print(i)
total = 0
total += max(xs(4), default=0)
print(total, [max(r, default=0) for r in [[1], []]])
