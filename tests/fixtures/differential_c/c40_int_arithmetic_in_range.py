"""C40: int arithmetic within 64 bits, and float arithmetic, are unchanged by overflow checks."""

import math


def main() -> int:
    x: int = 2**62
    y: int = x - 1 + x
    print(y, -y - 1, y // 3, y % 7, y * -1)
    print(0.1 + 0.2, 1e308 * 10.0, 3 * 1.5, 2 + 0.5, -2.5, math.sqrt(4.0) + math.sin(0.0))
    f: float = 1.5
    f += 2
    f *= 3
    print(f, int(f))
    n: int = 5
    n -= 7
    n <<= 3
    n >>= 1
    print(n, -n, abs(n))
    return 0


if __name__ == "__main__":
    main()
