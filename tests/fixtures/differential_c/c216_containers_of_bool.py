"""C216: lists, dicts and sets hold bool, and print True and False."""


def part1() -> int:
    flags: list[bool] = [True, False, True]
    flags.append(1 > 2)
    print(
        flags,
        flags[0],
        len(flags),
        flags.count(True),
        flags.index(False),
        True in flags,
        sum(flags),
        max(flags),
        min(flags),
    )
    flags[1] = not flags[1]
    for f in flags:
        print(f, end=" ")
    print()
    print(flags.pop(), flags.pop(0), flags)
    flags.insert(0, False)
    flags.remove(True)
    flags.reverse()
    flags.extend([True, False])
    flags += [False]
    print(flags, flags[1:3], flags == [True], f"{flags[0]}", str(flags[1]), int(flags[1]) + 1)
    if flags[0]:
        print("yes")
    flags[0] = flags[0] and True
    flags[0] |= True
    print([x > 1 for x in range(4)], flags[0] + 1)
    return 0


def part2() -> int:
    d: dict[str, bool] = {"a": True}
    d["b"] = False
    e: dict[int, bool] = {1: False}
    e[2] = 3 > 2
    print(d, e, d["a"], e[2], d.get("z", True), e.get(1, True), d.pop("a"), d)
    for k, v in d.items():
        print(k, v)
    s: set[bool] = set()
    s.add(True)
    s.add(True)
    print(len(s), True in s, False in s)
    g: list[list[bool]] = [[False for _ in range(3)] for _ in range(2)]
    g[1][2] = True
    print(g, g[1][2], g[0][0] or g[1][2])
    c = {i: i % 2 == 0 for i in range(4)}
    print(c)
    u = [True, False]
    print(u, e.setdefault(9, True), e)
    return 0


def part3() -> int:
    n: int = 30
    sieve: list[bool] = [True for _ in range(n + 1)]
    sieve[0] = False
    sieve[1] = False
    i: int = 2
    while i * i <= n:
        if sieve[i]:
            for j in range(i * i, n + 1, i):
                sieve[j] = False
        i += 1
    print([k for k in range(n + 1) if sieve[k]])
    return 0


def main() -> int:
    part1()
    part2()
    part3()
    return 0


if __name__ == "__main__":
    main()
