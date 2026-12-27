"""C290: a name is read without a check only where every path has shown it to hold a value."""


def mk(n: int) -> int | None:
    return n if n >= 0 else None


def ms(n: int) -> str | None:
    return str(n) if n >= 0 else None


def show(x: int | None, tag: str) -> None:
    try:
        y: int = x + 1
        print(tag, y)
    except TypeError as e:
        print(tag, e)


def a(n: int) -> None:
    x = mk(n)
    if x is not None or n < -5:
        try:
            print("or", x + 1)
        except TypeError as e:
            print("or", e)
    if not (x is None):
        print("not", x + 1)
    if not (x is None or x == 3):
        print("not-or", x + 1)
    if x is None and n < 100:
        x = 50
    show(x, "a")
    print(x + 1)


def b(n: int) -> int:
    x = mk(n)
    while True:
        if x is None:
            x = mk(n + 2)
            n += 2
            continue
        if x > 4:
            return x
        x = x + 1
        if x == 3:
            x = None


def c(n: int) -> str:
    x = mk(n)
    for i in range(4):
        if i == 2:
            x = None
        elif x is None:
            break
        else:
            x += i
    else:
        x = 9
    return f"{x}"


def d(n: int) -> str:
    s = ms(n)
    out: str = ""
    for i in range(3):
        if s is None:
            s = "z"
            continue
        t = s + str(i)
        s = None if i == 1 else t
        out += t
    if s is None:
        return out
    return out + s


def e(n: int) -> int:
    x = mk(n)
    try:
        if x is None:
            raise ValueError("none")
        n = x + 1
        x = None
        raise RuntimeError("later")
    except ValueError:
        x = 7
    except RuntimeError:
        try:
            n = x + 1
        except TypeError:
            n = -100
            x = 0
    return x + n


def g(x: int | None, y: int | None) -> int:
    if x is None and y is None:
        return 0
    if x is None:
        return -1 if y is None else y
    if y is None:
        return x
    return x if x > y else y


def h(xs: list[int | None]) -> int:
    n: int = 0
    prev: int | None = None
    for x in xs:
        if prev is not None and x is not None:
            n += x - prev
        prev = x
    return n + (prev if prev is not None else 1000)


def main() -> None:
    for n in range(-7, 5):
        a(n)
        print(b(n), c(n), d(n), e(n), g(mk(n), mk(-n)), h([mk(n), mk(n + 1), mk(-n)]))


if __name__ == "__main__":
    main()
