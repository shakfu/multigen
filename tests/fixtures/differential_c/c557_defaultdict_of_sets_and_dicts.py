from collections import Counter, defaultdict, deque


def main() -> None:
    d = defaultdict(set)
    d[1].add(2)
    d[1] |= {5, 6}
    d[2] = {1}
    for k in d:
        print(k, sorted(d[k]))
    for s in d.values():
        s.discard(5)
        print(len(s), 6 in s)
    total: set[int] = set()
    for s in d.values():
        total |= s
    print(sorted(total), len(d[7]), 7 in d)
    m = defaultdict(dict)
    m["a"]["x"] = 1
    m["b"]["y"] = 2
    m["a"]["x"] += 5
    for k, inner in m.items():
        for j, v in inner.items():
            print(k, j, v)
    print(m["zz"], len(m))


main()
