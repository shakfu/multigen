from typing import NamedTuple


class P(NamedTuple):
    x: int
    y: int


def most(*xs: int) -> int:
    return max(*xs)


def main() -> None:
    xs: list[int] = [3, 1, 2]
    print(max(*xs), min(*xs), max(*xs, 10), min(0, *xs), max(*xs, *xs))
    print(max(*[4, 5]), most(1, 2, 3))
    ss: list[str] = ["b", "aa"]
    print(max(*ss), min(*ss, "a"), max(*ss, key=len), min(*ss, "zzz", key=lambda s: -len(s)))
    print(max(*[1.5, 2.5]), max(*(x * x for x in xs)), max(*range(5)))
    print(max(*{1, 5}), max(*(1, 2)))
    t: tuple[int, int] = (7, 8)
    print(max(*t), min(*t, 3))
    ps: list[P] = [P(1, 2), P(0, 5)]
    print(max(*ps), min(*ps, P(0, 0)), max(*ps, key=lambda p: p.y))
    for n in range(3):
        one: list[int] = list(range(n))
        try:
            print(max(*one))
        except TypeError as e:
            print(e)
    try:
        fs: list[float] = [1.0]
        print(min(*fs, key=lambda f: -f))
    except TypeError as e:
        print(e)


if __name__ == "__main__":
    main()
