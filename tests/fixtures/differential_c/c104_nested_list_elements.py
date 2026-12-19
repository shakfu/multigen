"""C104: an element of a list of lists is read, grown in place and bounds-checked."""


def main() -> int:
    rows: list[list[int]] = [[1], [2, 3]]
    print(len(rows[0]), rows[1][1])
    rows[0].append(7)
    rows[1].append(rows[0][1] + 1)
    print(len(rows[0]), rows[0][1], len(rows[1]), rows[1][2])
    try:
        print(rows[0][5])
    except IndexError:
        print("index error")
    r: list[int] = rows[1]
    print(len(r), r[2])
    return 0


if __name__ == "__main__":
    main()
