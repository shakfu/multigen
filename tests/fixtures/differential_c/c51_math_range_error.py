"""C51: a math function whose result overflows raises OverflowError, uncaught, as in CPython.

C's exp returned inf.
"""

import math


def main() -> int:
    x: float = 700.0
    print(math.exp(x))
    print(math.exp(x + 300.0))
    return 0


if __name__ == "__main__":
    main()
