"""C304: dicts with tuple keys, and dicts of tuples."""


def case_dkey() -> None:
    d: dict[tuple[int, int], int] = {}
    d[1, 2] = 3
    d[1, 2] += 4
    d[0, 1] = 9
    print(d, (1, 2) in d, (5, 5) in d, (5, 5) not in d, len(d))
    print(d.get((1, 2), 0), d.get((7, 7), -1))
    for k in d:
        print(k, d[k])
    for (x, y), v in d.items():
        print(x, y, v)
    print(sorted(d), sorted(d.items()), list(d.keys()), list(d.values()))
    try:
        print(d[9, 9])
    except KeyError as e:
        print("missing", e)
    print(d.pop((1, 2)), d)
    d.setdefault((3, 3), 1)
    del d[0, 1]
    print(d)
    d.clear()
    print(d, len(d))


def case_kinds() -> None:
    a: dict[tuple[str, int], str] = {("x", 1): "one", ("y", 2): "two"}
    a["x", 1] = "uno"
    print(a)
    b: dict[tuple[float, bool], list[int]] = {}
    b[0.0, True] = [1]
    b[-0.0, True].append(2)
    print(b)
    c: dict[tuple[str, tuple[int, int]], tuple[int, int]] = {}
    c["k", (1, 2)] = (3, 4)
    print(c, c["k", (1, 2)][1])
    e = {(1, 2): 5, (3, 4): 6}
    print(e, e[3, 4])
    f = {(i, i + 1): i * i for i in range(3)}
    print(f)
    g = {i: (i, str(i)) for i in range(3)}
    print(g)


def case_dicts() -> None:
    d: dict[str, int] = {"x": 3, "y": 1, "z": 2}
    items = list(d.items())
    print(items)
    for k, v in sorted(d.items()):
        print(k, v)
    for k, v in sorted(d.items(), key=lambda kv: kv[1]):
        print(k, v)
    top = sorted(d.items(), key=lambda kv: (-kv[1], kv[0]))
    print(top, top[0])
    best = max(d.items(), key=lambda kv: kv[1])
    print(best)
    for kv in d.items():
        print(kv, kv[0])
    pos: dict[str, tuple[int, int]] = {"a": (1, 2)}
    pos["b"] = (3, 4)
    print(pos, pos["a"][1])
    for k, (x, y) in pos.items():
        print(k, x + y)
    p = pos.get("a")
    q = pos.get("zz")
    print(p, q, q is None)
    if p is not None:
        print(p[0])
    print({k: v[0] for k, v in pos.items()})
    print({v: k for k, v in d.items()})


def case_setdict() -> None:
    d: dict[int, tuple[str, float]] = {}
    d[1] = ("one", 1.0)
    d[2] = ("two", 2.5)
    for k in d:
        name, val = d[k]
        print(k, name, val)
    d[1] = (d[1][0] + "!", d[2][1])
    print(d, d.pop(1), len(d), 1 in d)
    for name, val in d.values():
        print(name, val)
    print(list(d.items()))
    x = d.get(7, ("none", 0.0))
    print(x)


def find(d: dict[tuple[int, int], str], k: tuple[int, int] | None) -> str:
    if k is None:
        return "none"
    if k in d:
        return d[k]
    return "?"


def case_optkeys() -> None:
    d = {(1, 2): "a"}
    print(find(d, None), find(d, (1, 2)), find(d, (2, 2)))
    r = d.get((1, 2))
    print(r, d.get((0, 0)))


def ways(r: int, c: int, memo: dict[tuple[int, int], int]) -> int:
    if r == 0 or c == 0:
        return 1
    if (r, c) in memo:
        return memo[r, c]
    memo[r, c] = ways(r - 1, c, memo) + ways(r, c - 1, memo)
    return memo[r, c]


def case_memo() -> None:
    m: dict[tuple[int, int], int] = {}
    print(ways(12, 12, m), len(m))


def case_count() -> None:
    pts = [(1, 2), (3, 4), (1, 2)]
    counts: dict[tuple[int, int], int] = {}
    for p in pts:
        counts[p] = counts.get(p, 0) + 1
    print(counts)
    for p, n in sorted(counts.items(), key=lambda kv: (-kv[1], kv[0])):
        print(p, n)
    best = max(counts, key=lambda p: counts[p])
    print(best)
    groups: dict[tuple[int, int], list[str]] = {}
    for i, p in enumerate(pts):
        groups.setdefault(p, []).append(str(i))
    print(groups)
    inv = {v: k for k, v in counts.items()}
    print(inv)


def case_big() -> None:
    d: dict[tuple[int, int], int] = {}
    for i in range(200):
        for j in range(50):
            d[i, j] = i * j
    t = 0
    for (i, j), v in d.items():
        t += v - i + j
    print(t, len(d), d[199, 49])
    s = {(i // 2, "a" + str(i % 3)) for i in range(3000)}
    print(len(s))


def main() -> None:
    case_dkey()
    case_kinds()
    case_dicts()
    case_setdict()
    case_optkeys()
    case_memo()
    case_count()
    case_big()


if __name__ == "__main__":
    main()
