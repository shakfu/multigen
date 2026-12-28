from collections import Counter, defaultdict, deque


def main() -> None:
    c = Counter()
    for ch in "hello":
        c[ch] += 1
    print(c)
    d = Counter(a=2)
    d.update(a=1)
    print(d)


main()
