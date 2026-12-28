from collections import Counter, defaultdict, deque


def main() -> None:
    q = deque(range(3))
    q.extend(range(3, 6))
    q.extend(x * x for x in range(3))
    q.extendleft((8, 9))
    q += (4, 5)
    print(q)
    q.extend(q)
    print(q)
    w = deque(sorted([3, 1]))
    w.extend({"a": 1}.values())
    w.extend(sorted({4, 2}))
    print(w)


main()
