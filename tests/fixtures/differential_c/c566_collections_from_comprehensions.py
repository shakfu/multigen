from collections import Counter, defaultdict, deque


def main() -> None:
    lines = ["a b", "b c"]
    c = Counter(w for line in lines for w in line.split())
    print(c)
    c2 = Counter([w.upper() for line in lines for w in line.split()])
    print(c2)
    d = defaultdict(list)
    for line in lines:
        for i, w in enumerate(line.split()):
            d[w].append((i, line))
    print(d, d["b"][-1], d["b"][0][1], len(d["b"]))
    print(max(len(v) for v in d.values()), sum(len(v) for v in d.values()))


main()
