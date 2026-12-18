"""C56: str(), print() and f-strings of floats match CPython's repr, at the edges of its format switch.

Pins the shortest-round-trip format of multigen_float_repr.
"""

import math


def main() -> int:
    vals: list[float] = [
        1e16,
        9999999999999998.0,
        123456789012345678.0,
        1.5e300,
        -0.0,
        1e-5,
        0.0001,
        100.0,
        1e15,
        12345.678,
        5e-324,
        1.7976931348623157e308,
        0.30000000000000004,
        2.5e-5,
    ]
    for v in vals:
        print(v, str(v), f"{v}", f"[{v}]")
    print(str(math.inf), f"{-math.inf}", str(math.nan))
    return 0


if __name__ == "__main__":
    main()
