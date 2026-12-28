"""C653: `:=` that did not run, and tests that also narrow `T | None`."""

from typing import Optional


class Item:
    def __init__(self, name: str) -> None:
        self.name = name


def look(k: int) -> Optional[Item]:
    return Item("i" + str(k)) if k > 0 else None


def f(n: int) -> str:
    if n > 0 and (k := n * 2) > 2:
        print("big", k)
    if n > 5 and (s := "x" * n) != "":
        print(s)
    if n > 1 and (it := look(n)) is not None:
        print("found")
    if n == 1:
        return str(k)
    if n == 0:
        return str(k)
    if n == 3:
        return s
    if n == 6:
        return s + it.name
    if [z for z in range(n) if (last := z) > 3]:
        print("some")
    print(last)
    return "end"


for n in [1, 0, 3, 6, 7, 2, -1]:
    try:
        print(f(n))
    except UnboundLocalError as e:
        print(n, e)
