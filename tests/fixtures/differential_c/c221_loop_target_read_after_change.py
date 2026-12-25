"""C221: a loop target read after its loop still names a row, so a later change to the row reaches it."""


def main() -> int:
    m: list[list[int]] = [[1], [2]]
    for r in m:
        print(r)
    m[1].append(4)
    print(r)
    return 0


if __name__ == "__main__":
    main()
