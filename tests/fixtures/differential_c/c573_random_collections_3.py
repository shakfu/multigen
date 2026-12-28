from collections import Counter, defaultdict, deque


def run(i: int, d: defaultdict[tuple[int, int], int], c: Counter[tuple[int, int]], q: deque[int]) -> int:
    s = "abcde"
    n = i
    g: defaultdict[tuple[int, int], list[int]] = defaultdict(list)
    h: defaultdict[tuple[int, int], set[int]] = defaultdict(set)
    nn: defaultdict[tuple[int, int], defaultdict[int, int]] = defaultdict(lambda: defaultdict(int))
    d2 = defaultdict(int, {(0, i % 2): 4})
    c2 = Counter([(n % 3, 0), (1, i % 2), (3, i % 2)])
    q2: deque[int] = deque([1, 2], maxlen=4)
    try:
        for x1 in sorted(c):
            print(x1)
            c.update(c2)
        c = c | c2
        print({a: sorted(b.items()) for a, b in nn.items()})
    except (KeyError, IndexError, ValueError, RuntimeError) as e:
        print("caught", e)
    for x3 in d:
        print(x3)
        h[(1, i % 2)].add(len(d))
        h[(1, i % 2)].add(q[0])
    del q[len(d)]
    for x4, y4 in d.items():
        n += y4
        print(sorted(d.items(), key=lambda t: (t[1], t[0])))
    n = sum(len(v) for v in g.values()) + sum(len(v) for v in h.values())
    print(max(d, key=d.get))
    c.update(c2)
    for x7, y7 in h.items():
        y7.add(i * 2 - n)
        print(x7, sorted(y7))
    print(d, d2, c, c2, q, q2, len(g), len(h), len(nn))
    return n % 1000


def main() -> None:
    d: defaultdict[tuple[int, int], int] = defaultdict(int)
    c: Counter[tuple[int, int]] = Counter()
    q: deque[int] = deque()
    t = 0
    for i in range(4):
        try:
            t += run(i, d, c, q)
        except (KeyError, IndexError, ValueError, RuntimeError) as e:
            print("stop", e)
    print(t, d, c, q)


main()
