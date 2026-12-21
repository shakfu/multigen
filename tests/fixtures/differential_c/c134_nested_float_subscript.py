"""C134: a nested read of a list[list[float]] is a float, in a new variable and in a return."""


def total(m: list[list[float]]) -> float:
    return m[0][0] + m[1][0]


def main() -> int:
    m: list[list[float]] = [[1.5], [2.25]]
    x = m[0][0] + m[1][0]
    print(x, total(m))
    return 0


if __name__ == "__main__":
    main()
