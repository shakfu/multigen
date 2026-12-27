"""C398: loops, conditions, try and stores among the statements of a module, and names that functions use."""

import math
import sys

LIMIT = 10
DEBUG = LIMIT > 5
SQUARES: dict[int, int] = {}
for i in range(LIMIT):
    SQUARES[i] = i * i
PRIMES: list[int] = []
for n in range(2, 40):
    if all(n % p != 0 for p in PRIMES):
        PRIMES.append(n)
if DEBUG:
    LEVEL = "debug"
elif LIMIT == 3:
    LEVEL = "three"
else:
    LEVEL = "info"
total = 0
count: int
count = 0
while total < 20:
    total += count
    count += 1
assert count > 0, "count"
try:
    PORT = int("80x")
except ValueError as e:
    print("bad port", e)
    PORT = 8080
finally:
    print("port done")


class Item:
    made = 0

    def __init__(self, name: str) -> None:
        self.name = name
        Item.made += 1

    @property
    def size(self) -> int:
        return len(self.name)

    @size.setter
    def size(self, n: int) -> None:
        self.name = self.name[:n]


ITEMS: list[Item] = []
for word in "red green blue".split():
    ITEMS.append(Item(word))
last = ITEMS[-1]
last.size = 2
print(last.name, last.size, Item.made)
Item.made = 40
index = 0
x = 1.5
a, b = 3, 2
print(a, b, x)


def report() -> None:
    print(LEVEL, PORT, count, total, sum(PRIMES), SQUARES[4])
    print([it.name for it in ITEMS], Item.made, math.floor(2.5))


def find(name: str) -> int:
    global index
    for index in range(len(ITEMS)):
        if ITEMS[index].name == name:
            return index
    return -1


report()
print(find("green"), index)


def main() -> int:
    report()
    for i in range(2):
        print(i)
    return 7


if __name__ == "__main__":
    print("start")
    code = main()
    print("code", code)
    sys.exit(code)
