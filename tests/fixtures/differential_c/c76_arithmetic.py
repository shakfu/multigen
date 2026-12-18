"""C76: int and float arithmetic, augmented assignment, comparisons, rounding and float printing."""


def ops(a: int, b: int) -> None:
    print(a + b, a - b, a * b, a // b, a % b, a / b, a**2)
    print(-a // b, -a % b, a // -b, a % -b, divmod_like(a, b))
    print(a & b, a | b, a ^ b, ~a, a << 3, a >> 1, -a >> 1)
    print(a == b, a != b, a < b, a <= b, a > b, a >= b)


def divmod_like(a: int, b: int) -> int:
    return (a // b) * b + a % b


def fops(x: float, y: float) -> None:
    print(x + y, x - y, x * y, x / y, x // y, x % y, x**2, -x)
    print(x == y, x < y, abs(-x), round(x), round(2.5), round(3.5), round(-0.5))
    print(x + 1, 2 * y, x // 1, 7 % y, 1 / 3, 2**-1, 2.0**0.5)


def mixed(n: int, f: float) -> None:
    total: float = 0.0
    total += n
    total *= f
    total -= 1
    print(total, n + f, n * f, n / 2, n < f, float(n), int(f), int(-2.7))
    k: int = 17
    k //= 5
    k %= 2
    k **= 3
    k <<= 2
    k |= 1
    k ^= 3
    k &= 6
    k >>= 1
    print(k, min(3, 1, 2), max(4, 9), min(2.5, 1.5), abs(-7), abs(-2.5))


def main() -> int:
    ops(17, 5)
    ops(-17, 5)
    fops(7.5, 2.0)
    fops(-7.5, 2.0)
    mixed(7, 1.5)
    print(10**18, 2**62, -(2**63) // -1 if False else 0, 1e20, 1e-7, 123456789.0, 0.1 + 0.2)
    print(1e16, 1e15, 123456789012345678.0, 5e-324, 1.7976931348623157e308, -0.0)
    return 0


if __name__ == "__main__":
    main()
