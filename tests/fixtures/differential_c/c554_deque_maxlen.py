from collections import Counter, defaultdict, deque


def main() -> None:
    dq: deque[str] = deque(maxlen=0)
    dq.append("a")
    print(dq, len(dq))
    e: deque[int] = deque([1, 2, 3], 2)
    print(e)
    e.extendleft([7, 8, 9])
    print(e)
    try:
        e.insert(0, 1)
    except IndexError as x:
        print(x)
    e.rotate(1)
    print(e, e.copy(), e.index(9))
    try:
        e.index(100)
    except ValueError:
        print("gone")
    e.rotate(-5)
    print(e)


main()
