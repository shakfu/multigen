"""`:=` with isinstance, enums, exceptions, element stores and iteration."""

from enum import IntEnum


class A:
    def __init__(self) -> None:
        self.n = 1


class B(A):
    def __init__(self) -> None:
        super().__init__()
        self.k = 2


def made(i: int) -> A:
    return B() if i else A()


def isi() -> None:
    for i in range(2):
        if isinstance(x := made(i), B):
            print(x.k)
        x = made(1)
        if isinstance(x, B) and (x := made(0)).n == 1:
            print(x.n)


class L(IntEnum):
    A = 1
    B = 2


def enu() -> None:
    if (v := L(2)) > 1:
        print(v, repr(v))
    if v := L.A:
        print(v)
    print([w.name for i in range(1, 3) if (w := L(i)) > 1])


def small(n: int) -> int:
    if n > 2:
        raise ValueError("big")
    return n


def tryy() -> None:
    s = "a"
    n = 0
    try:
        while (n := small(n + 1)) and (s := s + "b"):
            pass
    except ValueError as e:
        print(e, n, s)
    finally:
        print((s := s + "!"))


def sub2() -> None:
    d = {"a": 1}
    d[(k := "b")] = 5
    d[k] += 1
    print(d, k, d[(k := "a")])
    xs = [1, 2]
    xs[(i := 1)] = 7
    xs[i := 0] += 2
    del d[(j := "a")]
    print(xs, i, d, j)


def ev(n: int) -> list[int]:
    out: list[int] = []
    i = 0
    while (i := i + 1) < n:
        out.append(i)
    return out


def gen() -> None:
    print(ev(4), sum((q := v) * 2 for v in ev(4)), q)
    for z in ev(3):
        print(z)
    with open("/dev/null") as h:
        print(len(t := h.read()), t)
    assert (m := 2) == 2, f"{m}"
    print({(c := a): c + 1 for a in ev(3)}, c, len({(c := a) for a in ev(3)}))
    print("%" if (o := 1) else "", min(o, (o := 5)), max((o := 1), o))


if __name__ == "__main__":
    isi()
    enu()
    tryy()
    sub2()
    gen()
