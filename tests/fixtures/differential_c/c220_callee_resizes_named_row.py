"""C220: a function that grows an element of its parameter changes a row the caller has named.

C printed the row as it was before the call.
"""


def grow(d: list[list[int]]) -> None:
    for i in range(9):
        d[0].append(i)


def main() -> int:
    d: list[list[int]] = [[1]]
    xs: list[int] = d[0]
    grow(d)
    print(xs, d)
    return 0


if __name__ == "__main__":
    main()
