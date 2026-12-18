"""C93: a method call on a list element is refused, not pasted onto the element's C text."""


def main() -> int:
    rows: list[list[int]] = [[1], [2]]
    rows[0].append(7)
    print(len(rows[0]))
    return 0


if __name__ == "__main__":
    main()
