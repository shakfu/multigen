"""C115: a parameter both mutated and rebound is refused."""


def f(xs: list[int]) -> int:
    xs.append(1)
    xs = [5]
    return len(xs)


def main() -> int:
    ys: list[int] = []
    print(f(ys), len(ys))
    return 0


if __name__ == "__main__":
    main()
