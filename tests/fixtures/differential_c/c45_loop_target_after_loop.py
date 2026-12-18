"""C45: a for target keeps its last value after the loop, as in Python.

C declared the target inside the for, so a variable of the same name bound before the loop
kept its old value: the loops below printed 0 where Python prints 4 and 5.
"""


def rebound() -> None:
    i: int = 0
    for i in range(5):
        pass
    print(i)
    x: int = 0
    xs: list[int] = [4, 5, 6]
    for x in xs:
        if x == 5:
            break
    print(x)


def last_index(xs: list[int], target: int) -> int:
    i: int = -1
    for i in range(len(xs)):
        if xs[i] == target:
            break
    return i


def first_word(ws: list[str]) -> str:
    w: str = ""
    for w in ws:
        if len(w) > 3:
            break
    return w


def main() -> int:
    xs: list[int] = [3, 9, 4]
    print(last_index(xs, 9), last_index(xs, 7))
    ws: list[str] = ["a", "bb", "dddd", "e"]
    print(first_word(ws))
    fw: str = first_word(ws)
    print(fw)
    d: dict[int, int] = {5: 50, 6: 60}
    k: int = 0
    v: int = 0
    for k, v in d.items():
        pass
    print(k, v)
    for j in range(3):
        pass
    print(j)
    total: int = 0
    for j in range(2):
        total += j
    print(j, total)
    rebound()
    f: float = 0.0
    fs: list[float] = [1.5, 2.5]
    for f in fs:
        pass
    print(f)
    return 0


if __name__ == "__main__":
    main()
