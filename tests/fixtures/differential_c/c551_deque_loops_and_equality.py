from collections import Counter, defaultdict, deque


def main() -> None:
    d = deque([3, 1, 2])
    for x in d:
        for y in d:
            if x < y:
                continue
            if y == 1:
                break
        else:
            print("e", x)
    n = 0
    while d:
        n += d.pop()
        if n > 3:
            break
    print(n, d, sorted(d), min(d), any(x > 2 for x in d), sum(d))
    a, b = deque([1]), deque([1])
    print(a == b, a != b, a is b, a == deque([1, 2]))
    print(a + b)
    c = d if n > 100 else deque([7, 8])
    print(c)


main()
