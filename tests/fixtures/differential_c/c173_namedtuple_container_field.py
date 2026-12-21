"""C173: a NamedTuple is copied, so a container field would get one header per copy."""

from typing import NamedTuple


class P(NamedTuple):
    xs: list[int]


def main() -> int:
    a: list[int] = [1]
    p = P(a[:])
    q = p
    p.xs.append(2)
    print(q.xs, p.xs)
    return 0


if __name__ == "__main__":
    main()
