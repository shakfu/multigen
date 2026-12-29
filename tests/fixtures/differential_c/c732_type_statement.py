from typing import TypeAlias

Name: TypeAlias = str
type Pair = tuple[Name, int]


def f(p: Pair) -> Name:
    return p[0]


print(f(("a", 1)))
