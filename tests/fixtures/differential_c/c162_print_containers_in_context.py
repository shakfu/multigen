"""C162: print() of containers in parameters, loops, a nested row and a try block."""


def add(xs: list[int], v: int) -> None:
    xs.append(v)
    print("in add", xs)


def show(d: dict[str, int], fs: list[float]) -> None:
    print(d, fs)


def main() -> int:
    xs: list[int] = []
    for i in range(3):
        add(xs, i)
        print(i, xs)
    d: dict[str, int] = {"a": 1}
    show(d, [2.5])
    grid: list[list[int]] = [[1], [2, 3]]
    for i in range(2):
        print(grid[i])
    try:
        print(xs)
        raise ValueError("v")
    except ValueError:
        print("caught", xs)
    return 0


if __name__ == "__main__":
    main()
