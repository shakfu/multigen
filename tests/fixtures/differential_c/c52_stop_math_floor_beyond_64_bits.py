"""C52: math.floor of a float beyond 64 bits stops the program under the integer overflow contract.

C's floor returned a double, which the caller printed as a float.
"""

import math


def main() -> int:
    x: float = 1e18
    print(math.floor(x))
    print(math.floor(x * 10.0))
    return 0


if __name__ == "__main__":
    main()
