"""C197: comprehensions with two if clauses, tested in order; dict comprehensions over lists."""


def small(x: int) -> bool:
    print("small", x)
    return x < 4


def odd(x: int) -> bool:
    print("odd", x)
    return x % 2 == 1


def main() -> None:
    xs: list[int] = [1, 2, 3, 4, 5]
    words: list[str] = ["a", "bb", "ccc", "bb"]
    print([x for x in xs if small(x) if odd(x)])
    print({x: x * 10 for x in xs if small(x) if odd(x)})
    print(len({x for x in xs if odd(x) if small(x)}))
    lengths: dict[str, int] = {w: len(w) for w in words}
    print(lengths)
    halves: dict[int, float] = {x: x / 2 for x in xs if x > 3}
    print(halves)


if __name__ == "__main__":
    main()
