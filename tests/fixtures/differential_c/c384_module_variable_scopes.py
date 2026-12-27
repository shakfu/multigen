"""C384: locals, parameters and comprehension targets hide a module variable."""

from typing import Final

total: int = 0
name: str = "g"
items: list[int] = [1, 2, 3]
LIMIT: Final = 5
RATE: Final[float] = 1.5
RED, GREEN, BLUE = 0, 1, 2


def shadow(total: int) -> int:
    total += 1
    return total


def local() -> str:
    name = "l"
    name += "x"
    return name


def comp() -> list[int]:
    ys = [items * 2 for items in items]
    return ys + items


def key(xs: list[int]) -> list[int]:
    return sorted(xs, key=lambda total: -total)


def add(n: int) -> None:
    global total
    for i in range(n):
        if i % 2 == 0:
            continue
        total += i


def swap() -> None:
    global items, name
    items, name = items[1:], name + "!"


def main() -> None:
    print(shadow(3), local(), name, comp(), key([1, 3, 2]))
    add(10)
    print(total, LIMIT, RATE, RED, GREEN, BLUE)
    swap()
    print(items, name)
    items[0] = 9
    items.append(4)
    print(items, items[-1], len(items))


if __name__ == "__main__":
    main()
