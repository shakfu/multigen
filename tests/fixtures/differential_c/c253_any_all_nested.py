"""C253: any() and all() in conditions, comprehensions, f-strings and arithmetic."""


def gen(n: int) -> list[int]:
    return [i for i in range(n)]


def check(xs: list[int]) -> bool:
    return all(x % 2 == 0 for x in xs) and not any(x > 10 for x in xs)


def main() -> int:
    m: list[list[int]] = [[2, 4], [6, 7], []]
    print([all(x % 2 == 0 for x in row) for row in m], [any(row) for row in m])
    print([[x * 2 for x in row] for row in m if row])
    xs: list[int] = [3, 0, 1]
    print(any(6 // x == 2 for x in xs))
    i: int = 0
    while not any(x > i for x in gen(i + 1)) and i < 4:
        i += 1
        if i == 1:
            print("one")
        elif all(x < i for x in gen(i)):
            print("less", f"{any(x == 2 for x in gen(i))}")
    print(i, check([2, 4]), check([12]), check([1]))
    n: int = sum(1 for x in gen(5) if any(x == y for y in xs))
    print(n, any(x > 1 for x in xs) + 1, any(range(2)), all(range(3)))
    fl: list[float] = [0.0, 0.5]
    print(any(fl), all(fl), any(f > 0.4 for f in fl if f))
    xs = [x for x in xs if x]
    x: int = 9
    print(xs, x, [x for x in range(3)], x)
    try:
        print(all(6 // x > 1 for x in [3, 0, 1]))
    except ZeroDivisionError:
        print("zero")
    return 0


if __name__ == "__main__":
    main()
