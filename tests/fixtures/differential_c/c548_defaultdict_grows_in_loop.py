from collections import Counter, defaultdict, deque


def main() -> None:
    d = defaultdict(int, {"a": 1})
    try:
        for k in d:
            d[k + "x"] += 1
    except RuntimeError as e:
        print(e)
    print(len(d))


main()
