"""C186: generator expressions consumed whole by sum, max and sorted; their side effects print in order."""


def g(x: int) -> int:
    print("g", x)
    return x


def main() -> None:
    xs: list[int] = [1, 2, 3]
    print(sum(g(x) for x in xs))
    print(max(g(x) for x in xs))
    print(sorted(g(x) for x in xs))


if __name__ == "__main__":
    main()
