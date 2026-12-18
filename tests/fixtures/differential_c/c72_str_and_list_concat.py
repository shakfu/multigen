"""C72: str += and list + / += build new values; copies of list[str] do not share buffers."""


def build(n: int) -> str:
    out: str = ""
    for i in range(n):
        out += str(i)
        out += ","
    return out


class Log:
    def __init__(self) -> None:
        self.text = ""

    def add(self, s: str) -> None:
        self.text += s + ";"


def concat() -> int:
    print(build(4))
    lg: Log = Log()
    lg.add("a")
    lg.add("b")
    print(lg.text)
    xs: list[int] = [1, 2]
    ys: list[int] = [3]
    zs: list[int] = xs + ys + [4, 5]
    print(len(zs), zs[0], zs[4], len(xs))
    xs += ys
    xs += xs
    print(len(xs), xs[5])
    ss: list[str] = ["abcdefghijklmnopqrstuvwxyz0123456789"]
    tt: list[str] = ss + ss
    tt[0] = "replaced-with-a-long-string-of-forty-chars"
    ss += ["q"]
    print(ss[0], tt[0], tt[1], len(ss))
    fs: list[float] = [0.5]
    fs += [1.5]
    print(fs[0] + fs[1])
    return 0


def literal() -> int:
    a: list[int] = [1, 2]
    b: list[int] = a + [3]
    print(len(b), b[2])
    return 0


def main() -> int:
    concat()
    literal()
    return 0


if __name__ == "__main__":
    main()
