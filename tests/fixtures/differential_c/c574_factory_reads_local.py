from collections import Counter, defaultdict, deque


def main() -> None:
    n = 3
    d = defaultdict(lambda: n)
    print(d["a"])


main()
