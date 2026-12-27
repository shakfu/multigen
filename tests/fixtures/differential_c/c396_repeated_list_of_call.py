"""C396: a repeated list calls a function in it once, and shares an instance in it."""


class Node:
    def __init__(self, v: int) -> None:
        self.v = v
        print("made", v)


def rows() -> None:
    grid = [[0] * 2] * 3
    grid[0][1] = 7
    print(grid)


def f() -> int:
    print("f")
    return 1


def main() -> None:
    print([f()] * 3)
    rows()
    nodes = [Node(5)] * 2
    nodes[0].v = 6
    print(nodes[1].v)
    print([len("abc") + 1] * 2, 2 * [1.5, 2.5], "ab c".split() * 2)
    print([[0] * 2 for _ in range(2)] * 2)


if __name__ == "__main__":
    main()
