"""C71: Python truthiness of str, float, list and dict; and/or yield an operand; conditional expressions."""


def scalars() -> int:
    e: str = ""
    if e:
        print("empty str is true")
    else:
        print("empty str is false")
    f: float = 0.0
    if f:
        print("zero float true")
    else:
        print("zero float false")
    n: int = 0
    while n:
        print("never")
    if not e:
        print("not empty")
    if e or n:
        print("or true")
    else:
        print("or false")
    return 0


def containers() -> int:
    xs: list[int] = []
    if xs:
        print("empty list true")
    else:
        print("empty list false")
    d: dict[str, int] = {}
    if not d:
        print("empty dict")
    return 0


def operands() -> int:
    a: int = 0
    b: int = 5
    c: int = a or b
    d: int = b and 7
    print(c, d)
    s: str = "" or "fallback"
    print(s)
    return 0


def first_word(s: str) -> str:
    return s or "<empty>"


def pick(xs: list[int], d: dict[str, int], f: float) -> str:
    out: str = ""
    out += "L" if xs else "l"
    out += "D" if d else "d"
    out += "F" if f else "f"
    return out


def mixed() -> int:
    a: int = 0
    b: int = 5
    c: int = a or b
    d: int = b and 7
    e: int = a and b
    print(c, d, e, a or 0, b or 9, 3 and 4 and 0)
    print(first_word(""), first_word("x"))
    print(2.5 or 1.0, 0.0 or 1.5, "" and "x", "a" and "b")
    xs: list[int] = []
    m: dict[str, int] = {}
    print(pick(xs, m, 0.0))
    xs.append(1)
    m["k"] = 1
    print(pick(xs, m, -0.5))
    print(not xs, not "", not 0.0, not 3)
    big: int = 10 if b > 3 else 20
    label: str = "big" if big > 15 else "small"
    print(big, label, 1.5 if not a else 2.5, True if a else False)
    total: int = 0
    n: int = 3
    while n:
        total += n
        n -= 1
    print(total)
    s: str = "abc"
    count: int = 0
    while s:
        s = s[1:]
        count += 1
    print(count)
    vs: list[int] = [0, 1, 2, 0, 3]
    words: list[str] = ["", "a", "", "b"]
    ys: list[int] = [v for v in vs if v]
    ws: list[str] = [w for w in words if w]
    print(len(ys), len(ws), ws[0])
    if xs and m and not s:
        print("all")
    return 0


def sign(n: int) -> int:
    return 1 if n > 0 else -1


def conditional() -> int:
    s: str = "pos" if sign(3) > 0 else "neg"
    print(sign(-2), s, 1.5 if sign(1) > 0 else 2.5)
    return 0


def main() -> int:
    scalars()
    containers()
    operands()
    mixed()
    conditional()
    return 0


if __name__ == "__main__":
    main()
