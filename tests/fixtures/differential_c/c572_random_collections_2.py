from collections import Counter, defaultdict, deque


def run(i: int, d: defaultdict[int, int], c: Counter[int], q: deque[int]) -> int:
    s = "abcde"
    n = i
    g: defaultdict[int, list[int]] = defaultdict(list)
    h: defaultdict[int, set[int]] = defaultdict(set)
    nn: defaultdict[int, defaultdict[int, int]] = defaultdict(lambda: defaultdict(int))
    d2 = defaultdict(int, {i % 4: 4})
    c2 = Counter([0, 3, n])
    q2: deque[int] = deque([1, 2], maxlen=5)
    c = c | c2
    n = q.popleft()
    for x1, y1 in enumerate(q):
        print(x1, y1)
        nn[i % 4][i] += 2
        n = q.index(q[0]) + q.count(len(d))
        if len(q) > 3:
            break
    else:
        print("done")
    d.update(d2)
    print(max(d, key=d.get))
    n = d.pop(i % 4, len(q) - 1)
    q2.append(len(d))
    print(c)
    n = q.popleft()
    for x2 in q:
        n += x2
        q.rotate(c[i % 4])
    d.update(d2)
    for x5 in g:
        print(x5)
        if q == q2:
            for x3, y3 in d.items():
                n += y3
                d[3] -= len(q) - 1
                q += [1, 2]
    n = d.get(1, q[0])
    print(d, d2, c, c2, q, q2, len(g), len(h), len(nn))
    return n % 1000


def main() -> None:
    d: defaultdict[int, int] = defaultdict(int)
    c: Counter[int] = Counter()
    q: deque[int] = deque(range(4))
    t = 0
    for i in range(4):
        try:
            t += run(i, d, c, q)
        except (KeyError, IndexError, ValueError, RuntimeError) as e:
            print("stop", e)
    print(t, d, c, q)


main()
