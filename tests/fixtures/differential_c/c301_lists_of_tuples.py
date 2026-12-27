"""C301: sort, search and change lists of tuples."""


def case_lists() -> None:
    xs: list[tuple[str, int]] = [("b", 2), ("a", 3), ("a", 1)]
    xs.append(("c", 0))
    for name, n in xs:
        print(name, n)
    for i, (name, n) in enumerate(xs):
        print(i, name, n)
    print(xs)
    xs.sort()
    print(xs, sorted(xs, reverse=True))
    print(min(xs), max(xs), ("a", 3) in xs, ("z", 3) in xs, xs.index(("b", 2)), xs.count(("a", 1)))
    xs.remove(("a", 1))
    print(xs, len(xs), xs[0][0], xs[-1][1])
    ys = [n for _, n in xs]
    print(ys, sum((n for _, n in xs)))
    print(sorted(xs, key=lambda p: (-p[1], p[0])))
    last = xs.pop()
    print(last, xs == [("a", 3), ("b", 2)], xs != [("a", 3)])


def case_loopmut() -> None:
    xs = [(1, "a"), (2, "b"), (3, "c")]
    for t in xs:
        if t[0] == 2:
            xs.remove(t)
    print(xs)
    ys = [1, 2, 3]
    for i, y in enumerate(ys):
        if i < 3:
            ys.append(y * 10)
    print(ys)
    zs = [4, 5]
    for i, z in enumerate(zs):
        i = i * 2
        print(i, z)


def case_sorttup() -> None:
    xs = [("b", 1), ("a", 2), ("B", 1), ("a", 1)]
    xs.sort(key=lambda t: t[1])
    print(xs)
    xs.sort(key=lambda t: (t[1], t[0]), reverse=True)
    print(xs)
    for i, (a, b) in enumerate(sorted(xs)):
        print(i, a, b)
    print(min(xs, key=lambda t: t[1]), max(xs, key=lambda t: t[0]))
    print(sorted([(1.5, True), (1.5, False), (-0.5, True)]))
    ns = [((1, 2), "x"), ((1, 1), "y")]
    print(sorted(ns), sorted(ns, key=lambda t: t[1]), min(ns))
    print(sorted([3, 1, 2], key=lambda n: (n % 2, n)))


def case_sortnest() -> None:
    xs = [(1, (2, "b")), (3, (1, "z")), (0, (2, "b")), (5, (2, "a"))]
    print(sorted(xs, key=lambda t: (t[1], t[0])))
    print(sorted(xs, key=lambda t: (-t[0], t[1])))
    print(min(xs, key=lambda t: (t[1], -t[0])), max(xs, key=lambda t: (len(t[1][1]), (t[1], t[0]))))
    d = {(1, 2): 5, (0, 9): 5, (4, 4): 1}
    print(sorted(d.items(), key=lambda kv: (-kv[1], kv[0])))
    xs.sort(key=lambda t: (t[1], t[0]), reverse=True)
    print(xs)


def case_itup() -> None:
    t = (3, 1, 2)
    for x in t:
        print(x)
    print(sum(t), max(t), min(t), sorted(t), len(t), 3 in t, 9 in t)
    print([x * 2 for x in t], list(t))
    a, b, c = t
    print(a, b, c, t[-1], t[-3])


def case_s1() -> None:
    pairs = [(1, "a"), (2, "b")]
    print([w for _, w in sorted(pairs, reverse=True)])


def case_s4() -> None:
    pairs = [(1, "a"), (2, "b")]
    print(pairs[:1])
    print([w for _, w in pairs[1:]])


def bfs(n: int) -> int:
    seen: list[tuple[int, int]] = [(0, 0)]
    queue: list[tuple[int, int, int]] = [(0, 0, 0)]
    best = 0
    while queue:
        x, y, d = queue.pop(0)
        best = max(best, d)
        for dx, dy in ((0, 1), (1, 0)):
            nx, ny = (x + dx, y + dy)
            if nx < n and ny < n and ((nx, ny) not in seen):
                seen.append((nx, ny))
                queue.append((nx, ny, d + 1))
    return best


def case_bfs() -> None:
    print(bfs(4))


def main() -> None:
    case_lists()
    case_loopmut()
    case_sorttup()
    case_sortnest()
    case_itup()
    case_s1()
    case_s4()
    case_bfs()


if __name__ == "__main__":
    main()
