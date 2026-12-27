"""C327: a range() or a comprehension that reads the name its loop binds."""


def one() -> None:
    n = 3
    for n in range(n):
        print(n)
    m = 5
    for m in range(m, 7):
        print(m)


def two() -> None:
    n = 3
    print([n for n in range(n)])
    s = "abc"
    print([s for s in s])
    xs = [1, 2]
    for xs in [xs, xs]:
        print(xs)


def three() -> None:
    n = 2
    for n in range(n, n + 6, n):
        print(n)
    print([n for n in range(n - 3, n)], sum(n for n in range(n)), any(n > 3 for n in range(n)))
    print({n: n for n in range(n - 4, 9)})
    k = 4
    for k in reversed(range(1, k)):
        print(k)
    while k < 4:
        for k in range(k, 5):
            print(k)


def five() -> None:
    for w in ["ab", "cd"]:
        print(w)
    print([w + "!" for w in w.upper()], len(w))
    for i in range(3):
        t = [i for i in range(i)]
        print(t, i)
    for i in range(3):
        for i in range(i):
            print(i)
        print("end", i)


def main() -> None:
    one()
    two()
    three()
    five()


if __name__ == "__main__":
    main()
