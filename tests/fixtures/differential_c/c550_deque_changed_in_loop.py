from collections import Counter, defaultdict, deque


def main() -> None:
    d = deque([1, 2, 3])
    try:
        for i, x in enumerate(d):
            print(i, x)
            if i == 1:
                d.popleft()
    except RuntimeError as e:
        print(e)
    for x in reversed(d):
        print(x)
    for x in list(d):
        d.append(x)
    print(d)
    for x in d:
        d[0] = 100
    print(d, [a + b for a, b in zip(d, d)])


main()
