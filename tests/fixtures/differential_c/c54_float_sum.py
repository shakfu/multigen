"""C54: sum() of a list[float] matches CPython 3.12+, which uses Neumaier compensated summation.

C added naively: sum([0.1] * 10) printed 0.9999999999999999; CPython prints 1.0.
"""


def total(xs: list[float]) -> float:
    return sum(xs)


def main() -> int:
    tenths: list[float] = []
    for _ in range(10):
        tenths.append(0.1)
    print(total(tenths), sum(tenths) / 10.0)
    big: list[float] = [1e100, 1.0, -1e100]
    print(total(big))
    over: list[float] = [1e308, 1e308, -1e308]
    print(total(over))
    zeros: list[float] = [-0.0, -0.0]
    print(total(zeros))
    mixed: list[float] = [0.5, -2.25, 1e-17, 3.0, 1e16, -1e16]
    print(total(mixed))
    return 0


if __name__ == "__main__":
    main()
