"""C122: an int passed to a float dataclass field is refused."""

from dataclasses import dataclass


@dataclass
class Pt:
    x: float


def main() -> int:
    p: Pt = Pt(1)
    print(p.x)
    return 0


if __name__ == "__main__":
    main()
