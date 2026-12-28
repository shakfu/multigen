"""C488: random format specifications, round(), pow() and divmod(). Generated."""


def main() -> None:
    i0: int = -1
    f0: float = -1728.0
    s0: str = ""
    i1: int = 0
    f1: float = 0.41
    s1: str = "it's"
    i2: int = 7
    f2: float = 657.8400975568388
    s2: str = "it's"
    i3: int = -30
    f3: float = -0.0
    s3: str = "x\\y\n"
    i4: int = -1
    f4: float = -1.0
    s4: str = "long text here"
    i5: int = -1234567
    f5: float = 8.632396794012711e20
    s5: str = "héllo"
    w: int = 6
    p: int = 6
    t: bool = True
    u: bool = False
    xs: list[int] = [1, -2]
    fs: list[float] = [1.5, 2.0]
    ss: list[str] = ["a'", "b"]
    d: dict[str, int] = {"k": 2}
    print(
        "50%% %-15s, %#0s"
        % (
            s1,
            s0,
        )
    )
    print(round(f2, 1))
    print(
        "a %f, %+ s, %6.g"
        % (
            f2,
            i5,
            f0,
        )
    )
    print(round(i2, 2))
    print(f"[{s0:é^08.0}]")
    print(pow(p, 3) + i5 % 5)
    print(f"[{s3:*<14}]")
    print(f"[{s0:-<11.5s}]")
    print(
        "%07.9e, % .9r, % .1s"
        % (
            f5,
            f5,
            f1,
        )
    )
    print(oct(i2))
    print(f"{f0!s:<8}|")
    print(f"{f5:{w}.{p}f}")
    print(
        "%9.2s, %7s"
        % (
            s2,
            s4,
        )
    )
    print(f"{i4:{w}}")
    print(divmod(i3, 2.5))
    print(oct(i0))
    print(pow(i0, -1, 1009))
    print(f"{i2=}")
    print(f"{s4:<{w}.{p}}|")
    print("50%% %12g" % (i3,))
    print(f"[{f3:.8f}]")
    print(format(i4, "#010x"))
    print(f"[{s4:-<22.5s}]")
    print("[%0#9.9s]" % i4)
    print(oct(i5))
    print("[%+12.9f]" % f1)
    print(round(f1, 2))
    print(hex(i4))
    print(pow(i1, p, 97))
    print(f"[{s0:s}]")
    print(
        "% 11s, %011X, %09e"
        % (
            s3,
            i5,
            f4,
        )
    )
    print(
        "%-0G, %-.2r"
        % (
            f4,
            s0,
        )
    )
    print(f"[{s1:<20s}]")
    print("{a:>9}{b}".format(b=i0, a=p))
    print(f"[{s0:0>0.10s}]")
    print(f"[{s5:s}]")
    print(f"[{i5:-#10x}]")
    print(
        "50%% %14d, %-5i, %1x"
        % (
            f1,
            i4,
            i0,
        )
    )
    print("{a:>9}{b}".format(b=i5, a=p))
    print(divmod(f1 + 0, w + 1))
    print(f"[{f4:^e}]")
    print(f"{xs!r}{ss!r:>14}{fs}" + str(i4))
    print(f"{t:d}{u:>3}{t!s:>6}{t!r}" + str(i5))
    print("[%2.2s]" % s1)
    print(f"{s4=:>12}")
    print(f"{s0 = !s}")
    print(hex(i5))
    print(divmod(f3, p + 1))
    print("50%% %-.9s" % (s2,))
    print(divmod(f1 + 0, w + 1))
    print(f"{s0:<{w}.{p}}|")
    print(pow(p, 3) + i5 % 5)
    print(f"[{f0:>-6g}]")
    print(round(i5, -p))
    print(f"{i0:{w}.{p}f}")
    print(f"[{s1:<19}]")
    print(round(f5, -1))
    print(round(f0, -1))
    print(round(f4, 2))
    print(f"[{i1:2.10%}]")


main()
