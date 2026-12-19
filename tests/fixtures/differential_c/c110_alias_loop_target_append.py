"""C110: growing a loop target that is a list element is refused."""


def main() -> int:
    grid: list[list[int]] = [[1], [2]]
    for row in grid:
        row.append(5)
    print(len(grid[0]))
    return 0


if __name__ == "__main__":
    main()
