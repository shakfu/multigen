"""C43: break and continue in while, range, list, dict and nested loops.

The C converter had no translation for either statement.
"""


def basic() -> None:
    t: int = 0
    for i in range(10):
        if i == 7:
            break
        if i % 2 == 0:
            continue
        t += i
    print(t)
    n: int = 0
    while True:
        n += 1
        if n < 5:
            continue
        if n > 8:
            break
        print(n)
    for i in range(0, 20, 3):
        if i > 10:
            break
        print(i)


def containers() -> None:
    xs: list[int] = [5, 8, 1, 9, 3]
    for x in xs:
        if x == 1:
            continue
        if x == 9:
            break
        print(x)
    d: dict[int, int] = {3: 30, 1: 10, 2: 20}
    for k, v in d.items():
        if k == 1:
            continue
        print(k, v)
    for k in d:
        if k == 1:
            break
        print(k)
    ws: list[str] = ["a", "stop", "b"]
    for w in ws:
        if w == "stop":
            break
        print(w)


def nested() -> None:
    for i in range(4):
        for j in range(4):
            if j > i:
                break
            if j == 1:
                continue
            print(i, j)


def set_continue() -> None:
    s: set[int] = {4, 7, 10, 13}
    t: int = 0
    for x in s:
        if x % 2 == 0:
            continue
        t += x
    print(t)


def main() -> int:
    basic()
    containers()
    nested()
    set_continue()
    return 0


if __name__ == "__main__":
    main()
