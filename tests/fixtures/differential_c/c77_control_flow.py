"""C77: if/elif chains, range forms, break/continue, nested loops, while True, assert."""


def classify(n: int) -> str:
    if n < 0:
        return "neg"
    elif n == 0:
        return "zero"
    elif n < 10:
        return "small"
    else:
        return "big"


def loops() -> None:
    total: int = 0
    for i in range(10):
        if i % 2 == 0:
            continue
        if i > 7:
            break
        total += i
    print(total)
    for i in range(10, 0, -3):
        print(i, end=" ")
    print()
    for i in range(5, 5):
        print("never")
    j: int = 0
    while True:
        j += 1
        if j >= 4:
            break
    print(j, i if False else -1)
    xs: list[int] = [3, 1, 4]
    for x in xs:
        for y in xs:
            if x == y:
                continue
            if x + y == 5:
                print("pair", x, y)
    n: int = 3
    while n > 0:
        n -= 1
        if n == 1:
            continue
        print("n", n)
    assert total == 16, "bad total"
    assert n == 0


def main() -> int:
    vals: list[int] = [-5, 0, 3, 42]
    for v in vals:
        print(classify(v))
    loops()
    k: int = 0
    for k in range(3):
        pass
    print("k", k)
    return 0


if __name__ == "__main__":
    main()
