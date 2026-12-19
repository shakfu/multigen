"""C93: a method call on a list element grows the element in place."""


def main() -> int:
    rows: list[list[int]] = [[1], [2]]
    rows[0].append(7)
    print(len(rows[0]))
    return 0


if __name__ == "__main__":
    main()
