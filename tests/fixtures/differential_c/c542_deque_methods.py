from collections import deque


def main() -> None:
    d = deque([1, 2, 3])
    d.append(4)
    d.appendleft(0)
    print(d, len(d), d[0], d[-1], d[2])
    d[1] = 10
    d.rotate(2)
    print(d)
    d.rotate(-3)
    print(d)
    d.extend([7, 8])
    d.extendleft([5, 6])
    print(d, 7 in d, 99 in d, d.count(7), d.index(7))
    d.remove(7)
    d.insert(1, 55)
    d.reverse()
    print(d, list(d), sum(d), max(d), sorted(d))
    for x in d:
        print(x, end=" ")
    print()
    for i, x in enumerate(d):
        print(i, x, end=";")
    print([x * 2 for x in d if x > 3])
    print(d.pop(), d.popleft())
    e = d.copy()
    e.clear()
    print(e, d, d == e, e == deque())
    w = deque(maxlen=3)
    for i in range(6):
        w.append(i)
        print(w, sum(w) / len(w))
    w.appendleft(9)
    print(w, w.maxlen)
    s: deque[str] = deque("abc", maxlen=2)
    s += ["q"]
    print(s, "".join(s))
    for i in range(200):
        d.append(i)
        if i % 3:
            d.popleft()
    print(d)
    del d[0]
    print(d[0], len(d))


if __name__ == "__main__":
    main()
