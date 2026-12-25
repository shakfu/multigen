"""C211: a row read before a call that may move it stays in use."""


def drop(g: list[list[int]]) -> int:
    g.pop(0)
    return len(g)


def main() -> None:
    g: list[list[int]] = [[1], [2], [3]]
    print(g[0], drop(g))


if __name__ == "__main__":
    main()
