"""C67: slices with steps, negative steps, omitted and out-of-range bounds, on lists and str."""


def show(xs: list[int]) -> None:
    if len(xs) > 0:
        print(len(xs), xs[0], xs[len(xs) - 1])
    else:
        print(0)


def main() -> int:
    xs: list[int] = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    show(xs[::-1])
    show(xs[::2])
    show(xs[1::3])
    show(xs[8:2:-2])
    show(xs[-1:-11:-1])
    show(xs[-100:100:4])
    show(xs[100:-100:-3])
    show(xs[2:8:-1])
    show(xs[5::-1])
    show(xs[:5:-1])
    step: int = -4
    show(xs[::step])
    fs: list[float] = [0.5, 1.5, 2.5]
    rf: list[float] = fs[::-1]
    print(len(fs[::-1]), rf[0])
    s: str = "hello"
    print(s[::2], s[::-1], s[1:4:2], s[4:0:-2], s[-2::-1], s[:: -1 * 2])
    u: str = "a\u00e9\u4e2d\U0001f600z"
    print(u[::-1], u[::2], u[-1:0:-3], len(u[1:4]))
    print("literal"[::-1], "abc"[5::-1], "x"[::-5])
    try:
        print(s[::0])
    except ValueError:
        print("zero step")
    try:
        show(xs[:: step - step])
    except ValueError:
        print("zero list step")
    ss: list[str] = ["a", "b", "c"]
    rs: list[str] = ss[::-1]
    print(rs[0], len(ss[::-2]))
    back = xs[7:1:-3]
    show(back)
    return 0


if __name__ == "__main__":
    main()
