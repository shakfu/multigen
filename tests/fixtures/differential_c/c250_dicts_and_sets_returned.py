"""C250: functions that return, receive and drop dicts and sets, also through an exception."""


def pick(a: dict[int, int], b: dict[int, int], first: bool) -> dict[int, int]:
    return a if first else b


def make(n: int) -> set[int]:
    return {i for i in range(n)}


def nothing() -> dict[str, int]:
    return {}


def empty_set() -> set[str]:
    return set()


def count(s: set[int]) -> int:
    s.add(-1)
    return len(s)


def fail(d: dict[str, int], n: int) -> int:
    local: dict[str, int] = {"t": n}
    s: set[int] = {n}
    d["called"] = len(local) + len(s)
    return d["missing"]


def main() -> None:
    a: dict[int, int] = {1: 1}
    b: dict[int, int] = {2: 2}
    chosen = pick(a, b, True)
    chosen[10] = 10
    chosen = pick(a, b, False)
    chosen[20] = 20
    print(a, b)
    print(len(make(4)), count(make(3)))
    n = nothing()
    n["q"] = 1
    print(n, nothing(), len(empty_set()))
    try:
        print(fail(n, 3))
    except KeyError:
        print("missing", n)
    cur: dict[int, int] = {}
    for i in range(4):
        prev = cur
        cur = {}
        cur[i] = len(prev)
        cur.update(prev)
    print(cur)
    late: set[int] = set()
    if len(cur) > 2:
        other: set[int] = {1}
        late = other
    late.add(5)
    print(len(late))
    if cur:
        print("true")
    if late:
        late.clear()
    print(not late, bool(cur))
    x = cur.setdefault(9, 9)
    cur.pop(9)
    cur.pop(99, 0)
    del cur[0]
    print(x, cur)
    d: dict[str, list[int]] = {}
    letters: list[str] = ["a", "b", "a"]
    for w in letters:
        d.setdefault(w, []).append(len(d))
    keep = d["a"]
    d.clear()
    keep.append(100)
    print(d, keep)


if __name__ == "__main__":
    main()
