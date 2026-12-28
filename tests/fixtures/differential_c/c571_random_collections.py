from collections import Counter, defaultdict, deque


def run(i: int, d: defaultdict[str, int], c: Counter[str], q: deque[int]) -> int:
    s = "abcde"
    n = i
    g: defaultdict[str, list[int]] = defaultdict(list)
    h: defaultdict[str, set[int]] = defaultdict(set)
    nn: defaultdict[str, defaultdict[int, int]] = defaultdict(lambda: defaultdict(int))
    d2 = defaultdict(int, {"c": 4})
    c2 = Counter(["a", "c", s[i % 5]])
    q2: deque[int] = deque([1, 2], maxlen=3)
    for x2, y2 in enumerate(q):
        print(x2, y2)
        c = +c
        for x1 in q:
            n += x1
            q.reverse()
            q.reverse()
        if q:
            break
    else:
        print("done")
    q[n] = 1
    n = d.pop(s[n % 5], len(d))
    q.insert(c["d"], c[s[n % 5]])
    n = q.index(len(q) - 1) + q.count(i * 2 - n)
    n = q.index(i) + q.count(i * 2 - n)
    print(d, d2, c, c2, q, q2, len(g), len(h), len(nn))
    return n % 1000


def main() -> None:
    d: defaultdict[str, int] = defaultdict(int)
    c: Counter[str] = Counter()
    q: deque[int] = deque(range(4))
    t = 0
    for i in range(4):
        try:
            t += run(i, d, c, q)
        except (KeyError, IndexError, ValueError, RuntimeError) as e:
            print("stop", e)
    print(t, d, c, q)


main()
