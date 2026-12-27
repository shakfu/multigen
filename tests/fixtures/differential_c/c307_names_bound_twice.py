"""C307: a rebound str parameter, a rebound loop variable named like a C function, and a loop variable assigned after its loop; bool() of a call."""


def f(a: str) -> str:
    print(a)
    a = "it's"
    return a + "!"


def g(a: str, n: int) -> int:
    if n > 1:
        a = "x"
    return len(a)


def case_rb() -> None:
    print(f("q" + str(1)), g("abc", 1), g("abc", 2))


def f_rb2(a: str, xs: list[str]) -> str:
    for a in xs:
        print(a)
    return a


def g_rb2(a: str, xs: list[str]) -> int:
    n = 0
    for a in xs:
        n += len(a)
    return n


def h(a: str, xs: list[str]) -> str:
    out = [a for a in xs]
    if len(xs) > 5:
        a = ""
    return a + str(len(out))


class K:
    def m(self, a: str) -> str:
        a = "lit"
        return a


def case_rb2() -> None:
    xs = ["p" + str(1), "q"]
    print(f_rb2("z", xs), f_rb2("z", []), g_rb2("w", xs), h("k", xs), K().m("u"))


class C:
    def __init__(self, n: int) -> None:
        self.n: int = n


def case_rb3() -> None:
    for y0 in made():
        print(y0.n)
        y0 = C(9)
        print(y0.n)
    log = C(3)
    log = C(4)
    print(log.n)


def made() -> list[C]:
    out: list[C] = [C(1), C(2)]
    return out


def case_reuse() -> None:
    for i in range(3):
        print(i)
    i = 0
    print(i)
    i = 5
    print(i)


def case_reuse2() -> None:
    xs = [3, 4]
    for x in xs:
        print(x)
    x = 9
    print(x)


def case_reuse3() -> None:
    xs = [3, 4]
    for x in xs:
        print(x)
    for x in xs:
        print(x)
    else:
        print(x)


def evens(n: int) -> list[int]:
    return [i for i in range(n) if i % 2 == 0]


def case_boolcall() -> None:
    t = (1, bool(evens(0)))
    print(t, bool(evens(3)))


def main() -> None:
    case_rb()
    case_rb2()
    case_rb3()
    case_reuse()
    case_reuse2()
    case_reuse3()
    case_boolcall()


if __name__ == "__main__":
    main()
