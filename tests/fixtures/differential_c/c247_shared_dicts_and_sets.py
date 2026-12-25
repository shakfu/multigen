"""C247: dicts and sets held by several names, parameters and fields."""


class Box:
    def __init__(self) -> None:
        self.seen: set[int] = set()
        self.by_id: dict[int, int] = {}
        self.names: dict[str, int] = {}
        self.words: set[str] = set()


def add(s: set[int], n: int) -> set[int]:
    s.add(n)
    return s


def put(d: dict[int, int], k: int) -> None:
    d[k] = k * 2


def both(a: set[int], b: set[int]) -> int:
    a.add(100)
    b.add(200)
    return len(a) + len(b)


def rebind(d: dict[int, int]) -> int:
    d[1] = 1
    d = {}
    d[5] = 5
    d[6] = 6
    return len(d)


def rebind_str(d: dict[str, int]) -> int:
    d["x"] = 1
    d = {}
    d["y"] = 2
    return len(d)


def fresh(n: int) -> dict[int, int]:
    d: dict[int, int] = {}
    for i in range(n):
        d[i] = i
    return d


def main() -> None:
    s: set[int] = {1, 2}
    t = s
    t.add(3)
    print(len(s), 3 in s, both(s, s), both(s, t), len(s))
    u = add(s, 9)
    u.discard(1)
    print(len(s), 1 in s, 1 in t)
    d: dict[int, int] = {1: 2}
    e = d
    e[4] = 5
    put(d, 7)
    put(e, 8)
    print(d, e, rebind(d), d)
    names: dict[str, int] = {"a": 1}
    more = names
    more["b"] = 2
    print(names, rebind_str(names), names)
    b = Box()
    b.seen = s
    b.by_id = d
    b.names = names
    s.add(1000)
    d[1000] = 1
    names["zz"] = 26
    print(len(b.seen), b.by_id, b.names)
    b.seen.add(1001)
    b.by_id[1001] = 1
    print(1001 in s, 1001 in d)
    c = b
    c.words.add("hello")
    print("hello" in b.words, len(b.words))
    b.seen = set()
    b.by_id = {}
    b.names = {}
    print(len(s), len(d), len(names), len(b.seen), len(b.by_id), len(b.names))
    b.by_id = fresh(3)
    for k, v in b.by_id.items():
        b.by_id = fresh(5)
        print(k, v)
    print(b.by_id)
    for k in b.names:
        print(k)
    built: dict[str, int] = {"p": 1, "q": 2, "r": len(b.names)}
    b.names = built
    for name in b.names.keys():
        b.names = {}
        b.names[name] = 1
        print(name, b.names)
    d = d
    d = {k: v + 1 for k, v in d.items()}
    print(d, e)
    empty: dict[int, int] = d
    empty = e if len(d) > 100 else d
    empty[77] = 7
    print(77 in d)


if __name__ == "__main__":
    main()
