from collections import Counter, defaultdict, deque


def grow(q: deque[int]) -> None:
    q.append(1)


def main() -> None:
    q = deque([1, 2])
    try:
        for x in q:
            grow(q)
    except RuntimeError as e:
        print(e)
    try:
        ys = [x for x in q if q.pop() > 0]
        print(ys)
    except RuntimeError as e:
        print(e)


main()
