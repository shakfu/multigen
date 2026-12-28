from collections import Counter, defaultdict, deque


def main() -> None:
    c = Counter([1, 2, 2, 3, 3, 3])
    for k, n in c.most_common(2):
        print(k, n)
    c[10] = -4
    print(+c, -c, c.total(), c.most_common(0), c.most_common(-1), c.most_common(None))
    print(list(c.elements()), sorted(c.values()), list(c.keys()), max(c, key=c.get))


main()
