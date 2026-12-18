"""C63: except with a tuple of types, and try/else, inside loops and across calls."""


def classify(n: int) -> str:
    try:
        if n == 1:
            raise ValueError("v")
        if n == 2:
            raise KeyError("k")
        if n == 3:
            raise ZeroDivisionError("z")
        if n == 4:
            raise RuntimeError("r")
    except (ValueError, KeyError):
        return "value-or-key"
    except (ZeroDivisionError, Exception):
        return "other"
    else:
        return "none"
    return "unreachable"


def guarded_else(n: int) -> int:
    total: int = 0
    try:
        total = n * 2
    except ValueError:
        total = -1
    else:
        total += 1
        if n > 5:
            raise ValueError("big")
    return total


def outer(n: int) -> int:
    try:
        return guarded_else(n)
    except ValueError:
        return 99


def loop_else(xs: list[int]) -> int:
    count: int = 0
    for x in xs:
        try:
            if x < 0:
                raise IndexError("neg")
        except (IndexError, TypeError):
            count += 100
            continue
        else:
            if x == 0:
                break
            count += x
    return count


def main() -> int:
    for i in range(5):
        print(i, classify(i))
    print(outer(3), outer(7))
    print(loop_else([1, -2, 3, 0, 5]))
    try:
        print(10 // (len("") * 1))
    except (ValueError, ZeroDivisionError):
        print("caught division")
    return 0


if __name__ == "__main__":
    main()
