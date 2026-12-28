from collections import Counter, defaultdict, deque


def main() -> None:
    d = defaultdict(int)
    for w in "a b a".split():
        d[w] = d[w] + 1
    print(d, d["a"] > 1)
    best = ""
    for w in d:
        if best == "" or d[w] > d[best]:
            best = w
    print(best)
    inv: defaultdict[int, list[str]] = defaultdict(list)
    for k, v in d.items():
        inv[v].append(k)
    for n in sorted(inv, reverse=True):
        print(n, sorted(inv[n]), ",".join(inv[n]))
    print(any(v > 1 for v in d.values()), all(k for k in d))
    seen = defaultdict(bool)
    seen["x"] = True
    print(seen["x"], seen["y"], seen)
    p = defaultdict(lambda: -1)
    p["a"] = 3
    print(p["a"], p["b"])
    inf = defaultdict(lambda: float("inf"))
    inf["s"] = 0.0
    print(inf["s"] < inf["t"], inf["q"])
    t = defaultdict(lambda: [0, 0])
    t["a"][1] += 5
    print(t["a"], t["b"])


main()
