"""C597: `a or b` of containers gives one of them, not a copy."""


def pick(a: list[int], b: list[int]) -> list[int]:
    return a or b


def main() -> None:
    x: list[int] = []
    y = [1, 2]
    z = pick(x, y)
    z.append(3)
    print(y, z is y, x or y or [5], x and y, y and x, len(x or [9, 9]))
    s: set[int] = set()
    t = s or {4}
    print(len(t), "yes" if s or t else "no")
    d: dict[str, int] = {}
    e = d or {"k": 1}
    d["j"] = 2
    print(e, d or {}, d or e, d is e, x is x, x is not y)
    names: list[str] = []
    print(names or ["none"], (names or ["q"])[0])


if __name__ == "__main__":
    main()
