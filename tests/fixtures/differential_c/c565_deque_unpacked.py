from collections import Counter, defaultdict, deque


def main() -> None:
    a, b = deque([1]), deque([2])
    a.append(b.popleft())
    print(a, b)
    x, y = a
    print(x, y)
    print(*a)
    print([*a, 5])
    first, *rest = a
    print(first, rest)


main()
