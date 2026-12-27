"""C283: an int that may be None."""


def find(xs: list[int], x: int) -> int | None:
    for i in range(len(xs)):
        if xs[i] == x:
            return i
    return None


def main() -> None:
    print(find([1, 2], 2) is None)


if __name__ == "__main__":
    main()
