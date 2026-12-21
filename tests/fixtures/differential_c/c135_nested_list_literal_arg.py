"""C135: a nested list literal passed as an argument builds a list of lists."""


def total(m: list[list[float]]) -> float:
    return m[0][0] + m[1][0]


def pick(m: list[list[int]]) -> int:
    return m[0][0] + m[1][1] + len(m[1])


def main() -> int:
    print(total([[1.5], [2.0]]), pick([[1], [2, 3]]))
    return 0


if __name__ == "__main__":
    main()
