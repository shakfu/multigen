from collections import Counter, defaultdict, deque


def main() -> None:
    c = Counter("abca")
    print(max(c, key=lambda k: c[k]), min(c.values()), c["a"] / c.total())
    print(sorted(c, key=lambda k: (-c[k], k)))
    print(sorted(c.items(), key=lambda kv: (-kv[1], kv[0])))
    print({k: v / 2 for k, v in c.items()})
    print("a" in c, "q" not in c, len(c), list(c), set(c) == {"a", "b", "c"})
    c.clear()
    print(c, len(c))
    c += Counter("zz")
    print(c)
    d = dict(Counter("ab"))
    d["b"] += 5
    print(d)


main()
