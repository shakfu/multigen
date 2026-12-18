"""C86: exceptions raised by code and by operations, caught across calls and nested handlers."""


def check(n: int) -> int:
    if n < 0:
        raise ValueError("negative")
    if n == 0:
        raise ZeroDivisionError("zero")
    return 100 // n


def safe(n: int) -> int:
    try:
        return check(n)
    except ValueError:
        return -1
    except ZeroDivisionError:
        return -2


def lookup(d: dict[str, int], k: str) -> int:
    try:
        return d[k]
    except KeyError:
        return -3


def index(xs: list[int], i: int) -> int:
    try:
        return xs[i]
    except IndexError:
        return -4


def nested(n: int) -> str:
    try:
        try:
            check(n)
        except ValueError:
            return "inner"
        return "ok"
    except Exception:
        return "outer"


def main() -> int:
    print(safe(5), safe(-1), safe(0))
    d: dict[str, int] = {"a": 1}
    print(lookup(d, "a"), lookup(d, "b"))
    xs: list[int] = [1, 2]
    print(index(xs, 1), index(xs, 5), index(xs, -1), index(xs, -3))
    print(nested(-1), nested(0), nested(4))
    try:
        print(int("abc"))
    except ValueError:
        print("bad int")
    try:
        zero: int = 0
        print(1 // zero)
    except ZeroDivisionError:
        print("div")
    try:
        fz: float = 0.0
        print(1.0 / fz)
    except ZeroDivisionError:
        print("fdiv")
    try:
        raise RuntimeError("boom")
    except RuntimeError:
        print("rt")
    return 0


if __name__ == "__main__":
    main()
