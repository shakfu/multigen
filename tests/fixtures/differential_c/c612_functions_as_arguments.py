"""C612: builtins, str methods, map, filter and key= with function values."""

from typing import Callable


def apply(xs: list[str], f: Callable[[str], str]) -> list[str]:
    return [f(x) for x in xs]


def order(xs: list[str], key: Callable[[str], int]) -> list[str]:
    return sorted(xs, key=key)


def best(xs: list[str], key: Callable[[str], int]) -> str:
    return max(xs, key=key)


def compose(f: Callable[[int], int], g: Callable[[int], str]) -> Callable[[int], str]:
    return lambda x: g(f(x))


def main() -> None:
    xs = ["pear", "fig", "banana"]
    print(apply(xs, str.upper), apply(xs, lambda s: s[::-1]))
    print(order(xs, len), best(xs, len), order(xs, lambda s: -len(s)))
    print(compose(abs, str)(-4) + "!")
    ks: list[Callable[[str], int]] = [len, lambda s: ord(s[0])]
    for k in ks:
        print(order(xs, k), min(xs, key=k))
    print(list(map(len, xs)), list(filter(lambda s: "n" in s, xs)), sum(map(len, xs)))
    print(list(map(lambda a, b: a * b, [1, 2, 3], [4, 5, 6])))
    for u in map(str.upper, xs):
        print(u)
    print(", ".join(map(str, [1, 2, 3])))


main()
