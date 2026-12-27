"""C323: reversed() of lists, strings and ranges; a loop follows changes to its list."""


def f(n: int) -> list[int]:
    print("f", n)
    return [n, n + 1, n + 2]


def main() -> None:
    xs = [1, 2, 3, 4]
    for x in reversed(xs):
        print(x)
    print(list(reversed(xs)), sum(reversed(xs)), max(reversed(xs)))
    s = "héllo"
    for c in reversed(s):
        print(c, end="")
    print()
    print("".join(reversed(s)), "-".join(reversed(["a", "b"])))
    for i in reversed(range(3)):
        print(i)
    for i in reversed(range(2, 5)):
        print(i)
    for a, b, k in [(0, 10, 3), (10, 0, -3), (5, 5, 3), (0, 9, 3), (5, 1, 1), (1, 5, -1)]:
        print(a, b, k)
        print(list(reversed(range(a, b))))
        print(
            list(reversed(range(a, b, 3))),
            list(reversed(range(a, b, -3))),
            list(reversed(range(a, b, 1))),
            list(reversed(range(a, b, -1))),
        )
    for x in reversed(f(5)):
        print(x)
    for i, x in enumerate(reversed(xs)):
        print(i, x)
    for x, y in zip(xs, reversed(xs)):
        print(x, y)
    print([x * 2 for x in reversed(xs) if x > 1], [i * x for i, x in enumerate(reversed(xs))])
    ys = [2, 1, 2, 5, 2]
    for y in reversed(ys):
        if y == 2:
            ys.remove(y)
    print(ys)
    zs = [1, 2, 3, 4, 5]
    for z in reversed(zs):
        zs.pop()
        zs.pop(0)
        print(z, zs)
        if len(zs) == 1:
            break
    else:
        print("else")
    ps = [(1, "a"), (2, "b")]
    for n, t in reversed(ps):
        print(n, t)
    names = ["b", "a", "c"]
    for n2 in reversed(sorted(names)):
        print(n2)
    names.extend(reversed(names))
    print(names, 3 in reversed(xs), any(x > 3 for x in reversed(xs)))
    for x in reversed(xs + [7]):
        print(x)
    d = {"a": 1, "b": 2}
    for kk in reversed(list(d)):
        print(kk)
    for kk, vv in reversed(list(d.items())):
        print(kk, vv)
    m = [[1, 2], [3]]
    for row in reversed(m):
        for q in reversed(row):
            print(q)
    for q in reversed(m[0]):
        m[0] = [9]
        print(q)
    for w in reversed(names):
        names.clear()
        print(w)


if __name__ == "__main__":
    main()
