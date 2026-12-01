"""H6: slice bounds past either end, or negative, are clamped as in Python."""


def main() -> int:
    xs: list[int] = [1, 2, 3, 4]
    ts: list[int] = xs[1:10]
    print(len(ts))
    ys: list[int] = xs[-2:]
    print(ys[0])
    zs: list[int] = xs[:-1]
    print(len(zs))
    ws: list[int] = xs[-10:2]
    print(len(ws))
    vs: list[int] = xs[5:]
    print(len(vs))
    us: list[int] = xs[::2]
    print(us[1])
    return 0


if __name__ == "__main__":
    main()
