"""C210: == of lists of lists compares the inner lists."""


def main() -> None:
    g: list[list[int]] = [[1], [2]]
    print(g == [[1], [2]])


if __name__ == "__main__":
    main()
