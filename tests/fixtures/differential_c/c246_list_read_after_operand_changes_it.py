"""C246: an operand that changes a list runs before the operation reads the list's length and elements."""


def grow(xs: list[int]) -> int:
    xs.append(len(xs))
    return len(xs)


def more(xs: list[int]) -> list[int]:
    xs.append(50)
    return [len(xs)]


def main() -> None:
    xs: list[int] = [5, 6]
    print(xs[grow(xs) - 1], xs[-grow(xs)])
    print(xs + more(xs), xs == more(xs), xs[grow(xs) - 2 :], xs[: grow(xs)])
    print(grow(xs) in xs, more(xs) + xs)
    xs.insert(grow(xs), 77)
    print(xs)
    print(xs.pop(grow(xs) - 1), xs.index(grow(xs) - 1), xs.count(grow(xs) - 1))
    xs[grow(xs) - 1] = grow(xs)
    xs += more(xs)
    print(xs)


if __name__ == "__main__":
    main()
