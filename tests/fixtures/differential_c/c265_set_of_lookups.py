"""C265: with no try in the module, elements over a set may raise: nothing shows which was first."""


def main() -> int:
    s: set[int] = {3, 1, 2}
    d: dict[int, int] = {1: 5, 2: 6, 3: 5}
    print(len({d[x] for x in s}), sorted(d[x] for x in s), sum(12 // x for x in s))
    print(sum(d[x + 1] for x in s))
    return 0


if __name__ == "__main__":
    main()
