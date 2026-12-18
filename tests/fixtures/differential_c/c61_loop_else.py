"""C61: for/while with else, with break, nesting, try and the loop target."""


def find(xs: list[int], target: int) -> int:
    for x in xs:
        if x == target:
            print("found", x)
            break
    else:
        print("not found", target)
        return -1
    return target


def search_rows(n: int) -> None:
    for i in range(n):
        for j in range(n):
            if i * j == 6:
                print("pair", i, j)
                break
        else:
            print("row", i, "no pair")
            continue
        print("after inner break", i)
        break
    else:
        print("outer exhausted")


def guarded(n: int) -> int:
    k: int = 0
    while k < n:
        try:
            if k == 2:
                break
        except ValueError:
            print("never")
        k += 1
    else:
        print("while exhausted", k)
    return k


def last_index(n: int) -> int:
    i: int = -1
    for i in range(n):
        pass
    else:
        print("else sees", i)
    return i


def main() -> int:
    xs: list[int] = [3, 5, 7]
    print(find(xs, 5), find(xs, 4))
    search_rows(4)
    search_rows(2)
    print(guarded(5), guarded(1))
    print(last_index(3))
    d: dict[str, int] = {"a": 1, "b": 2}
    for k in d:
        if k == "z":
            break
    else:
        print("no z")
    return 0


if __name__ == "__main__":
    main()
