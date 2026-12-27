"""`:=` at module level, and in functions that bind a global by it."""

total = 0
limit = 10


def add(n: int) -> int:
    global total
    if (total := total + n) > 5:
        return total
    return -total


while (limit := limit // 2) > 1:
    print(limit)
print(add(3), add(4), total)
if (count := 3) > 2:
    print(count)


def show() -> None:
    print("count", count, total)


show()
data = [1, 2, 3]
if big := [d for d in data if d > 1]:
    print(big)
if (n := len(data)) == 3 and (last := data[-1]) == 3:
    print(n, last)
import math

print([r for v in data if (r := math.sqrt(v)) > 1.2])

g = 1


def f() -> int:
    global g
    if (g := g + 1) > 2:
        return g
    return 0


print(f(), f(), g)
if g > 100 and (never := 3):
    pass
total = 0
for i in range(3):
    if (sq := i * i) > 0:
        total += sq
print(total, sq)
