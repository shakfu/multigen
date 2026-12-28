"""C507: classes with __len__, __iter__, __getitem__ and __contains__, at module level and in fields."""

from typing import Iterator


class Stack:
    def __init__(self) -> None:
        self.__items: list[int] = []

    def push(self, x: int) -> None:
        self.__items.append(x)

    def __len__(self) -> int:
        return len(self.__items)

    def __iter__(self) -> Iterator[int]:
        return iter(self.__items)

    def __getitem__(self, i: int) -> int:
        return self.__items[i]

    def __delitem__(self, i: int) -> None:
        del self.__items[i]


S = Stack()
S.push(3)
S.push(4)
TOTAL: int = len(S) + S[0]


def total() -> int:
    return sum(S) + len(S)


class Group:
    def __init__(self) -> None:
        self.parts: dict[str, Stack] = {}
        self.count = 0

    def __iadd__(self, k: str) -> "Group":
        self.parts.setdefault(k, Stack()).push(len(k))
        self.count += 1
        return self

    def __getitem__(self, k: str) -> Stack:
        return self.parts[k]

    def __contains__(self, k: str) -> bool:
        return k in self.parts

    def __iter__(self) -> Iterator[str]:
        return iter(self.parts)


def main() -> None:
    print(TOTAL, total(), bool(S), len(Stack()), not Stack())
    print(list(S), sorted(S, reverse=True), max(S), [x * 2 for x in S], 3 in S, 9 in S)
    for i, x in enumerate(S):
        print(i, x)
    del S[0]
    print(len(S), S[-1], ", ".join(str(x) for x in S), {x for x in S} == {4}, set(S) == {4})
    g = Group()
    for w in "a bb a ccc bb a".split():
        g += w
    for k in g:
        print(k, len(g[k]), g[k][0], g[k][-1])
    print(g.count, "a" in g, "z" in g, "z" not in g, sorted(g))
    try:
        print(g["zz"][0])
    except KeyError as e:
        print("no", e)
    while len(S) < 4:
        S.push(len(S))
    first, *rest = list(S)
    print(first, rest, any(x > 3 for x in S), all(x for x in S))


if __name__ == "__main__":
    main()
