"""C662: `del xs[i:j:k]` for every sign of the step, and lists that own their elements."""


class N:
    def __init__(self, v: int) -> None:
        self.v = v


class H:
    def __init__(self) -> None:
        self.xs: list[str] = ["a", "b", "c", "d"]


def lo(n: int) -> int:
    print("lo", n)
    return n


for a in (-9, -2, 0, 1, 3, 9):
    for b in (-7, -1, 0, 2, 4, 9):
        for s in (-3, -1, 1, 2, 5):
            ys = [10, 11, 12, 13, 14]
            del ys[a:b:s]
            print(a, b, s, ys)
xs = [1, 2, 3, 4, 5, 6]
del xs[lo(1) : lo(3)]
print(xs)
del xs[2:]
print(xs)
del xs[:1]
print(xs)
del xs[:]
print(xs)
h = H()
del h.xs[1:3]
print(h.xs)
h.xs.append("e")
del h.xs[::2]
print(h.xs)
ns = [N(i) for i in range(6)]
keep = ns[2]
del ns[1:4]
print([n.v for n in ns], keep.v)
grid = [[1, 2], [3, 4], [5, 6]]
row = grid[1]
del grid[0][:1], grid[1:]
print(grid, row)
fs = [1.5, 2.5, 3.5]
del fs[-2:]
print(fs)
ts = [(1, "a"), (2, "b"), (3, "c")]
del ts[::-2]
print(ts)
try:
    del xs[::0]
except ValueError as e:
    print(e)
m = {"k": [1, 2, 3]}
del m["k"][1:]
print(m)
del m["k"], h.xs[0]
print(m, h.xs)
