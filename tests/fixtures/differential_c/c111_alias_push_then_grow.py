"""C111: growing a list after appending it to another grows that row."""


def main() -> int:
    grid: list[list[int]] = []
    row: list[int] = [1]
    grid.append(row)
    row.append(2)
    print(len(grid[0]))
    return 0


if __name__ == "__main__":
    main()
