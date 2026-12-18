"""C46: / by zero, 0.0 to a negative power, and an out-of-range list store raise as in CPython.

`/` and `**` on floats followed IEEE: 1.0 / 0.0 printed inf. `xs[5] = 3` wrote past the end of the list.
"""


def division() -> None:
    z: int = 0
    fz: float = 0.0
    try:
        print(10 / z)
    except ZeroDivisionError:
        print("int / zero")
    try:
        print(1.5 / fz)
    except ZeroDivisionError:
        print("float / zero")
    f: float = 3.0
    f /= 2.0
    print(f, 7 / 2)
    try:
        f /= fz
    except ZeroDivisionError:
        print("float /= zero")


def power() -> None:
    b: float = 2.0
    z: float = 0.0
    print(b**0.5, b**-1.0, (-b) ** 3.0, z**0.0, b**10)
    try:
        print(z**-1.0)
    except ZeroDivisionError:
        print("zero to a negative power")


def list_store() -> None:
    xs: list[int] = [1, 2, 3]
    last: int = -1
    xs[last] = 30
    xs[0] = 10
    print(xs[0], xs[2])
    m: list[list[int]] = [[1, 2], [3, 4]]
    m[last][last - 1] = 33
    print(m[1][0])
    ws: list[str] = ["a", "b"]
    ws[1] = "z"
    print(ws[1])
    try:
        m[0][5] = 1
    except IndexError:
        print("row index")
    try:
        xs[3] = 1
    except IndexError:
        print("list index")
    print(len(xs))


def main() -> int:
    division()
    power()
    list_store()
    return 0


if __name__ == "__main__":
    main()
