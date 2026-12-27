"""C406: a name that only one path binds, and a function uses, is refused."""

import math

if math.pi > 3:
    kind = "big"


def main() -> None:
    print(kind)


if __name__ == "__main__":
    main()
