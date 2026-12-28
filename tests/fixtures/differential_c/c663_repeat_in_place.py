"""C663: `xs *= n` changes the list that every name holds."""


class H:
    def __init__(self) -> None:
        self.xs: list[str] = ["a", "b"]


def n(k: int) -> int:
    print("n", k)
    return k


xs = [1, 2]
ys = xs
xs *= 3
print(xs, ys is xs)
xs *= 1
print(xs)
xs *= 0
print(xs, ys)
xs *= 5
print(xs)
h = H()
h.xs *= n(2)
print(h.xs)
h.xs *= -1
print(h.xs)
g = [[0]]
g *= 3
g[0].append(1)
print(g, g[1] is g[2])
d = {"k": [1.5]}
d["k"] *= 2
print(d)
gg = [[1], [2]]
gg[0] *= 3
print(gg)
s = "ab"
s *= 2
print(s)
bs = [True, False]
bs *= True
bs *= 2
print(bs)
