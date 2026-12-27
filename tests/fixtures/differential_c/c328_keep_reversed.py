"""C328: reversed() that is kept is refused: the iterator is used up by its first reader."""


def main() -> None:
    xs = [1, 2, 3]
    back = reversed(xs)
    print(list(back), list(back))


if __name__ == "__main__":
    main()
