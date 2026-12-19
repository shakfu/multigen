"""C103: a mutated parameter rebound by a comprehension is refused."""


def f(xs: list[int]) -> int:
    xs.append(1)
    squares: list[int] = [xs * xs for xs in range(3)]
    return len(squares)


def main() -> int:
    ys: list[int] = []
    print(f(ys))
    return 0


if __name__ == "__main__":
    main()
