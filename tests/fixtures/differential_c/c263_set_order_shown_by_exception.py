"""C263: which element raises first depends on the set's order, and the handler prints it."""


def main() -> int:
    s: set[int] = {33, 1, 18, 7}
    d: dict[int, int] = {1: 1}
    try:
        t: set[int] = {d[x] for x in s}
        print(len(t))
    except KeyError as e:
        print("missing", e)
    return 0


if __name__ == "__main__":
    main()
