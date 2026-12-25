"""C267: list(x), set(x) and dict(d) make a new container; the elements stay shared."""


class Queue:
    def __init__(self) -> None:
        self.items: list[int] = [1, 2, 3]
        self.seen: dict[str, int] = {"a": 1}


def numbers(n: int) -> list[int]:
    return list(range(n))


def main() -> int:
    q: Queue = Queue()
    for x in list(q.items):
        if x < 3:
            q.items.append(x * 10)
    copied: dict[str, int] = dict(q.seen)
    copied["b"] = 2
    print(q.items, q.seen, copied, numbers(4), list("h\u00e9y"), list(copied), list(copied.values()))
    rows: list[list[int]] = [[1], [2]]
    other: list[list[int]] = list(rows)
    other.append([3])
    other[0].append(9)
    print(rows, other)
    words: list[str] = ["b", "a", "b"]
    unique: set[str] = set(words)
    unique.add("c")
    print(len(unique), sorted(set(words)), sorted(list(unique)), len(list(unique)), sum(set([1, 1, 2])))
    empty: list[str] = list()
    empty.append("x")
    table: dict[int, str] = dict()
    table[1] = "y"
    print(empty, table, list(x * x for x in range(4)), len(set(x % 2 for x in range(9))), list(reversed_words(words)))
    same: set[int] = set(range(3))
    again: set[int] = set(same)
    again.add(7)
    print(len(same), len(again), 7 in same)
    return 0


def reversed_words(words: list[str]) -> list[str]:
    return list(words[::-1])


if __name__ == "__main__":
    main()
