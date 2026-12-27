"""C399: a script without main(): globals as tuple, chained and loop targets."""

lo: int
hi: int
lo, hi = 3, 9
a = b = 0
row: list[int] = []
other = row
i: int = 0
for i in range(5):
    if i == 3:
        break
    row.append(i)
w: str = ""
n: int = 0
pairs = {"x": 1, "y": 2}
for w, n in pairs.items():
    print(w, n)


def show() -> None:
    print(lo, hi, a, b, row, other, i, w, n)


def walk() -> int:
    global i, lo
    for i in range(3, 6):
        for lo in [7, 8]:
            row.append(i * lo)
    return i


show()
lo, hi = hi, lo
show()
print(walk())
show()
