"""C293: the TypeError of each operator applied to None."""


def mk(n: int) -> int | None:
    return n if n >= 0 else None


def ms(n: int) -> str | None:
    if n < 0:
        return None
    return "s" + str(n)


def loud(n: int) -> int:
    print("loud", n)
    return n


def main() -> None:
    a = mk(-1)
    b = mk(4)
    s = ms(-1)
    for k in range(12):
        try:
            if k == 0:
                print(a - 1)
            elif k == 1:
                print(1 * a)
            elif k == 2:
                print(b // a)
            elif k == 3:
                print(-a)
            elif k == 4:
                print(a <= 2)
            elif k == 5:
                print(2.5 > a)
            elif k == 6:
                print("x" + s)
            elif k == 7:
                print(s + "x")
            elif k == 8:
                b += a
            elif k == 9:
                print(s[0])
            elif k == 10:
                print(s < "a")
            elif k == 11:
                print(b**a)
        except TypeError as e:
            print(k, e)


if __name__ == "__main__":
    main()
