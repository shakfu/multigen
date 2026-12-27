"""C365: a class attribute computed from another class's, and used by a module constant."""


class Limits:
    LOW = 2
    HIGH = LOW * 10


class Other:
    TOP = Limits.HIGH + 1
    pairs = {"low": Limits.LOW}


STEP: int = Limits.LOW + 5


def clamp(n: int, top: int = 20) -> int:
    return min(max(n, Limits.LOW), top)


def main() -> None:
    LOW = 99
    print(Other.TOP, Other.pairs, STEP, clamp(1), clamp(50, Limits.HIGH), LOW)


if __name__ == "__main__":
    main()
