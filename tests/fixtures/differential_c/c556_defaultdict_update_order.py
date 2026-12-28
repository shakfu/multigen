from collections import Counter, defaultdict, deque


def main() -> None:
    d = defaultdict(int)
    xs = [1, 2]
    try:
        d["a"] += xs[5]
    except IndexError as e:
        print(e)
    print(d)
    d["b"] += xs.pop() + len(d)
    d["cc"[:1]] += xs.pop() + len(d)
    print(d, xs)
    print(d["k"], d)
    print(d, d["m"])
    s = d["n"] + d["n2"] * len(d)
    print(s, len(d))


main()
