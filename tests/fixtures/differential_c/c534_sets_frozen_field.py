"""C534: refused: an assignment to a field of a frozen dataclass."""

from dataclasses import dataclass


@dataclass(frozen=True)
class P:
    x: int


def main() -> None:
    p = P(1)
    p.x = 2
    print(p.x)


if __name__ == "__main__":
    main()
