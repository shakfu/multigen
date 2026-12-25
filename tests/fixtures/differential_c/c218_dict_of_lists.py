"""C218: a dict holds lists; `d[k].append(x)` and `d.setdefault(k, []).append(x)` change the stored one."""


def part1() -> int:
    g: dict[str, list[int]] = {"a": [1, 2], "e": []}
    g["b"] = []
    g["b"].append(5)
    g["a"].append(3)
    print(g, g["a"], g["a"][0], len(g["a"]), len(g), g["a"][-1], "b" in g, 2 in g["a"])
    for k, v in g.items():
        print(k, len(v), v, sum(v))
    for x in g["a"]:
        print(x)
    g["a"][0] = 9
    g["a"][1] += 1
    g["a"].sort()
    print(g["a"], g)
    row: list[int] = []
    row.append(4)
    g["r"] = row
    print(g, g.get("zz", []), g.get("a", []))
    if g["r"]:
        print("full")
    del g["r"]
    words = "the cat sat on the mat".split()
    by: dict[int, list[str]] = {}
    for word in words:
        if len(word) not in by:
            by[len(word)] = []
        by[len(word)].append(word)
    print(by)
    by2: dict[str, list[str]] = {}
    for word in words:
        by2.setdefault(word[0], []).append(word)
    print(by2, by2["t"][0].upper(), ",".join(by2["t"]))
    adj: dict[int, list[int]] = {i: [] for i in range(4)}
    adj[0].append(1)
    adj[1].append(2)
    adj[1].append(3)
    seen: set[int] = set()
    q: list[int] = [0]
    while len(q) > 0:
        n: int = q.pop(0)
        if n in seen:
            continue
        seen.add(n)
        print("visit", n)
        for m in adj[n]:
            q.append(m)
        for m in adj.get(n, []):
            q.append(m)
    print({k: len(v) for k, v in adj.items()}, adj)
    fl: dict[str, list[bool]] = {"z": [True]}
    ds: dict[str, list[float]] = {"z": [1.5]}
    ds["z"][0] = 2.5
    print(fl, ds, max(ds["z"]))
    return 0


def last(d: dict[str, list[int]]) -> int:
    best: list[int] = []
    for k in d:
        if len(d[k]) > len(best):
            best = d[k]
    print(best)
    return len(best)


def part2() -> int:
    d: dict[str, list[int]] = {}
    for i in range(3):
        row: list[int] = [i]
        row.append(i * 2)
        d[str(i)] = row
    print(d)
    print(d["0"] + d["2"], sorted(d["2"]))
    last(d)
    return 0


def part3() -> int:
    d: dict[str, list[int]] = {"a": [1], "b": [2]}
    for k, v in d.items():
        print(k, v)
    del d["a"]
    d["b"].append(3)
    print(d)
    m: list[list[int]] = [[1], [2]]
    for r in m:
        print(r)
    m[0].append(4)
    m.pop()
    print(m)
    d.clear()
    print(d)
    return 0


def part4() -> int:
    try:
        d: dict[str, list[int]] = {"a": [1]}
        d["a"].append(1)
        print(d["b"])
    except KeyError:
        print("missing", d)
    g: dict[int, str] = {}
    try:
        g[1] = "x"
        print(g[2])
    except KeyError as e:
        print(e, g)
    return 0


def main() -> int:
    part1()
    part2()
    part3()
    part4()
    return 0


if __name__ == "__main__":
    main()
