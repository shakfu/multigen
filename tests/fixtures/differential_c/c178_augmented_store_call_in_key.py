"""C178: op= whose key calls a function; C would call it twice."""


def pick(n: int) -> int:
    return n % 2


def main() -> None:
    xs: list[int] = [1, 2]
    xs[pick(3)] += 1
    print(xs)


if __name__ == "__main__":
    main()
