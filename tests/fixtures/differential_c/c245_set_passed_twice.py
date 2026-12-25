"""C245: one set passed twice to a function that changes one parameter."""


def f(xs: set[int], ys: set[int]) -> int:
    xs.add(3)
    return len(ys)


def main() -> None:
    s: set[int] = {1}
    print(f(s, s))


if __name__ == "__main__":
    main()
