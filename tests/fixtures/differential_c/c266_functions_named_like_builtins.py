"""C266: a module function replaces the builtin of the same name."""


def sum(a: list[int]) -> str:
    return "sum" + "!"


def str(a: list[int]) -> int:
    return a[0] + 1


def len(d: dict[int, int]) -> float:
    return d[1] / 2


def max(a: int, b: int) -> int:
    return a - b


def sorted(s: set[int]) -> bool:
    return 3 in s


def main() -> int:
    a: list[int] = [4, 5]
    d: dict[int, int] = {1: 3}
    s: set[int] = {3, 1}
    t: str = sum(a)
    n: int = str(a)
    print(t, sum(a), n, str(a), str(a) + 1, len(d), max(9, 2), sorted(s), min(a))
    return 0


if __name__ == "__main__":
    main()
